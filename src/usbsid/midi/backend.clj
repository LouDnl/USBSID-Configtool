;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; backend.clj (Configtool)
;; This file is part of USBSID-Configtool (https://github.com/LouDnl/USBSID-Configtool)
;; File author: LouD
;;
;; USBSID-Configtool
;; Copyright (C) 2024-2026  LouD
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.
;;
;; Additional permission under GNU GPL version 3 section 7
;;
;; If you modify this Program, or any covered work, by linking or combining it
;; with Clojure or any other library licensed under the Eclipse Public License
;; 1.0 or 2.0 (or a modified version of such a library), containing parts
;; covered by the terms of the Eclipse Public License, the licensors of this
;; Program grant you additional permission to convey the resulting work.
;; Corresponding Source for a non-source form of such a combination shall
;; include the source code for the parts of those libraries used as well as
;; that of the covered work.

(ns usbsid.midi.backend
  "Transport independent MIDI data layer. One protocol, a SysEx backend on
  a SysexTransport and a CDC placeholder. Backend choice is a pure function
  of the detected capabilities. No UI and no direct I/O."
  (:require
   [usbsid.midi.patch :as pt]
   [usbsid.midi.sysex :as sx]
   [usbsid.midi.transport :as tr]))


;;; Protocol

(defprotocol MidiDataBackend
  (ccmap-read! [b]
    "Read the whole CC map. Return {:entries {id number-or-nil}} with 64
    ids, or {:error kw}.")
  (ccmap-set! [b id number]
    "Set one id (nil number unassigns), then read back its page. Return
    {:ok true}, or {:error kw}. The error is a validate-set keyword when
    the pair is refused locally (no frame sent), :refused-by-board when the
    read back does not show the value, or :no-reply.")
  (ccmap-reset! [b mode]
    "Send RESET (mode 0 defaults, mode 1 clear), then read the map again.
    Return the ccmap-read! result, or {:error :bad-mode} with no frame sent.")
  (patch-read! [b kind index]
    "Read one slot of a kind (:sid :fmopl :arp). Return {:index n :data d},
    or {:error kw}: :bad-index (no frame sent), :no-reply.")
  (patch-read-all! [b kind]
    "Read every slot of a kind. Return {:entries {index data}}, or
    {:error :read-failed :index n} at the first slot without a reply.")
  (patch-write! [b kind index data]
    "Send LOAD for a slot (RAM only, no flash save), then read it back.
    Return {:ok true :data readback}, or {:error kw}. The error is a
    validation keyword (:bad-index, :out-of-range, :missing-field, ...,
    with :field) when refused locally (no frame sent), :refused-by-board when
    the read back differs from the data (the firmware arp clamp is applied
    to the expectation), or :no-reply.")
  (patch-capture! [b kind channel index]
    "Send the capture frame (live state of a 0-15 channel into a slot of
    kind :sid or :fmopl, RAM only), then read the slot back. Return
    {:ok true :data readback}, or {:error kw}: :bad-channel, :bad-index,
    :no-capture (kind :arp), :no-reply."))


;;; SysEx backend

(def default-send-timeout-ms
  "Wait after a frame that has no reply."
  30)

(defn- page-of [id] (quot id sx/ids-per-page))

(defn- send-only!
  "Send a frame that gets no reply. The wait ends at the timeout."
  [t frame timeout-ms]
  (tr/request! t frame (constantly false) timeout-ms)
  nil)

(defn- read-map!
  "Read pages 0-3 through the transport. Return {:entries m} and remember
  the map in the cache atom, or return {:error :read-failed}."
  [t cache]
  (if-let [v (tr/read-ccmap! t)]
    (let [m (into (sorted-map) (map-indexed vector) v)]
      (reset! cache m)
      {:entries m})
    {:error :read-failed}))

(defn- current-map
  "Return the cached map, reading it first when absent. Nil on failure."
  [t cache]
  (or @cache (:entries (read-map! t cache))))

(defn- patch-refusal
  "Return {:error kw} (with :field) for a failed validation map or keyword."
  [r]
  (if (map? r)
    (cond-> {:error (:reason r)} (:field r) (assoc :field (:field r)))
    {:error r}))

(defn- read-slot!
  [t kind index]
  (if-let [r (pt/validate-index kind index)]
    {:error r}
    (if-let [p (tr/read-patch! t kind index)]
      p
      {:error :no-reply})))

(defn- write-slot!
  [t kind index data timeout-ms]
  (if-let [r (or (pt/validate-index kind index) (pt/validate-data kind data))]
    (patch-refusal r)
    (do
      (send-only! t (pt/patch-load-frame kind index data) timeout-ms)
      (let [back (read-slot! t kind index)
            want (if (= :arp kind) (pt/normalize-arp data) data)]
        (cond
          (:error back)            back
          (= want (:data back))    {:ok true :data (:data back)}
          :else                    {:error :refused-by-board :data (:data back)})))))

(defn- capture-slot!
  [t kind channel index timeout-ms]
  (cond
    (nil? (:save (pt/kinds kind))) {:error :no-capture}
    (pt/validate-channel channel)  {:error :bad-channel}
    (pt/validate-index kind index) {:error :bad-index}
    :else
    (do
      (send-only! t (pt/patch-capture-frame kind channel index) timeout-ms)
      (let [back (read-slot! t kind index)]
        (if (:error back) back {:ok true :data (:data back)})))))

(defn- read-all-slots!
  [t kind]
  (loop [i 0 acc (sorted-map)]
    (if (= i (:count (pt/kinds kind)))
      {:entries acc}
      (let [r (read-slot! t kind i)]
        (if (:error r)
          {:error :read-failed :index i}
          (recur (inc i) (assoc acc i (:data r))))))))

(defrecord SysexBackend [transport cache send-timeout-ms]
  MidiDataBackend
  (ccmap-read! [_] (read-map! transport cache))
  (ccmap-set! [_ id number]
    (if-let [reason (sx/validate-set id number)]
      {:error reason}
      (if-let [cur (current-map transport cache)]
        (if-let [reason (sx/validate-set cur id number)]
          {:error reason}
          (do
            (send-only! transport (sx/ccmap-set-frame id number) send-timeout-ms)
            (if-let [page (tr/read-ccmap-page! transport (page-of id))]
              (do
                (swap! cache merge (:entries page))
                (if (= number (get (:entries page) id))
                  {:ok true}
                  {:error :refused-by-board}))
              {:error :no-reply})))
        {:error :read-failed})))
  (ccmap-reset! [_ mode]
    (if-not (contains? #{sx/reset-defaults sx/reset-clear} mode)
      {:error :bad-mode}
      (do
        (send-only! transport (sx/ccmap-reset-frame mode) send-timeout-ms)
        (reset! cache nil)
        (read-map! transport cache))))
  (patch-read! [_ kind index] (read-slot! transport kind index))
  (patch-read-all! [_ kind] (read-all-slots! transport kind))
  (patch-write! [_ kind index data]
    (write-slot! transport kind index data send-timeout-ms))
  (patch-capture! [_ kind channel index]
    (capture-slot! transport kind channel index send-timeout-ms)))

(defn sysex-backend
  "Build a SysEx backend on an open SysexTransport. Option
  :send-timeout-ms sets the wait after frames without a reply."
  ([transport] (sysex-backend transport {}))
  ([transport {:keys [send-timeout-ms] :or {send-timeout-ms default-send-timeout-ms}}]
   (->SysexBackend transport (atom nil) send-timeout-ms)))


;;; CDC backend placeholder

(defrecord CdcBackend []
  MidiDataBackend
  (ccmap-read! [_] {:error :not-implemented})
  (ccmap-set! [_ _id _number] {:error :not-implemented})
  (ccmap-reset! [_ _mode] {:error :not-implemented})
  (patch-read! [_ _kind _index] {:error :not-implemented})
  (patch-read-all! [_ _kind] {:error :not-implemented})
  (patch-write! [_ _kind _index _data] {:error :not-implemented})
  (patch-capture! [_ _kind _channel _index] {:error :not-implemented}))

(defn cdc-backend
  "Build the CDC placeholder. The firmware has no CDC commands for MIDI
  data yet. Every operation returns {:error :not-implemented}."
  []
  (->CdcBackend))


;;; Selection

(defn select-backend
  "Pick a backend from {:cdc-ccmap? :midi-port-found? :midi-enabled?}
  (missing keys count as false). Return {:backend :cdc|:sysex|nil :reason
  kw-or-nil}. CDC wins when supported. Else SysEx needs a port and MIDI
  enabled. The reason is :midi-disabled (port found, MIDI off),
  :no-midi-port (MIDI on, no port) or :unsupported (neither)."
  [{:keys [cdc-ccmap? midi-port-found? midi-enabled?]}]
  (cond
    cdc-ccmap?                         {:backend :cdc :reason nil}
    (and midi-port-found? midi-enabled?) {:backend :sysex :reason nil}
    midi-port-found?                   {:backend nil :reason :midi-disabled}
    midi-enabled?                      {:backend nil :reason :no-midi-port}
    :else                              {:backend nil :reason :unsupported}))
