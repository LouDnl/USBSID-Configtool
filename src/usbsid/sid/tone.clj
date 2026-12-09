;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; tone.clj (Configtool)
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

(ns usbsid.sid.tone
  "Test tone plan: pure builders for a 1 second tone on one SID.

  Plan format of `usbsid.sid.bus`. The EXIT block gates the voice off and
  silences the SID, the executor runs it after any failure."
  (:require
   [usbsid.config-model :as model]))

(def waveforms
  "Waveform choices with their SID control register bit."
  [{:key :pulse    :label "Pulse"    :bit 0x40}
   {:key :sawtooth :label "Sawtooth" :bit 0x20}
   {:key :triangle :label "Triangle" :bit 0x10}
   {:key :noise    :label "Noise"    :bit 0x80}])

(def waveform-by-key
  (into {} (map (juxt :key identity)) waveforms))

(def tone-ms
  "Gate on time in milliseconds."
  1000)

(def tone-hz
  "Pitch of the tone, noise uses `noise-hz`."
  440)

(def noise-hz
  "Fixed higher pitch for noise."
  2000)

(def ^:private write-cycles
  "Bus cycles waited before each write."
  6)

(def ^:private reg-freq-lo 0x00)
(def ^:private reg-pw-lo   0x02)
(def ^:private reg-control 0x04)
(def ^:private reg-ad      0x05)
(def ^:private reg-sr      0x06)
(def ^:private reg-volume  0x18)

(defn clock-hz
  "Return the clock in Hz of clock rate key `clock-key` (PAL without a known key)."
  [clock-key]
  (:value (get model/clock-rate-by-key clock-key (:pal model/clock-rate-by-key))))

(defn freq-reg
  "Return the 16 bit SID frequency register value of `hz` at clock `clock` Hz."
  [hz clock]
  (min 0xFFFF (Math/round (/ (* (double hz) 16777216.0) (double clock)))))

(defn tone-plan
  "Return a bus plan playing `waveform` (key of `waveforms`) for `tone-ms` on a
  SID. Offsets are relative to the SID base. `clock-key` is a config clock
  rate key, PAL when nil or unknown. Throw `ex-info` on an unknown waveform."
  [waveform clock-key]
  (let [wf (get waveform-by-key waveform)]
    (when-not wf
      (throw (ex-info (str "unknown waveform " (pr-str waveform)) {:waveform waveform})))
    (let [bit   (:bit wf)
          reg   (freq-reg (if (= :noise waveform) noise-hz tone-hz) (clock-hz clock-key))
          w     (fn [off v] [:w off v write-cycles])]
      {:enter []
       :body  (cond-> [(w reg-volume 0x0F)
                       (w reg-ad 0x00)
                       (w reg-sr 0xF0)
                       (w reg-freq-lo (bit-and reg 0xFF))
                       (w (inc reg-freq-lo) (bit-shift-right reg 8))]
                (= :pulse waveform) (into [(w reg-pw-lo 0x00)
                                           (w (inc reg-pw-lo) 0x08)])
                true                (into [(w reg-control (bit-or bit 0x01))
                                           [:ms tone-ms]]))
       :exit  [(w reg-control bit)
               (w reg-volume 0x00)
               (w reg-control 0x00)]})))

(defn- option-label
  "Return the short selector text of a SID: socket, SID number and bus address."
  [socket sid addr]
  (format "S%d SID %d $%02X" socket sid addr))

(defn sid-options
  "Return the SIDs in `config` as a vector of `{:key n :label text :base addr}`
  in address order, `n` is 1 for $00 up to 4 for $60 and `text` reads like
  \"S2 SID 1 $40\". SIDs of disabled sockets and a SID 2 of a single
  SID socket are left out. Without a config all four SIDs, labelled by number."
  [config]
  (if-not config
    (mapv (fn [n] {:key n :label (format "SID %d $%02X" n (* 0x20 (dec n)))
                   :base (* 0x20 (dec n))})
          (range 1 5))
    (->> (for [[si sk] [[1 :socket-one] [2 :socket-two]]
               :let [sock (get config sk)]
               :when (:enabled sock)
               [n idk present?] [[1 :sid1 true] [2 :sid2 (:dualsid sock)]]
               :when present?
               :let [addr (get-in sock [idk :addr])]
               :when (contains? #{0x00 0x20 0x40 0x60} addr)]
           {:key   (inc (quot addr 0x20))
            :label (option-label si n addr)
            :base  addr})
         (group-by :base)
         (map (comp first val))
         (sort-by :base)
         vec)))

(defn resolve-sid
  "Return the option of `options` with key `n`, else the first one, else nil."
  [options n]
  (or (first (filter #(= n (:key %)) options)) (first options)))
