;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; session.clj (Configtool)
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

(ns usbsid.midi.session
  "Async CC map operations for the UI. The transport and backend live in
  this namespace, outside the app state. Every call that touches the port
  runs in a future and reports through the :midi-ui state map."
  (:require
   [usbsid.midi.backend :as be]
   [usbsid.midi.files :as files]
   [usbsid.midi.sysex :as sx]
   [usbsid.midi.transport :as tr]
   [usbsid.state :as state]
   [usbsid.ui.sections.midi-ccmap :as cc]))


;;; Session holder

(defonce ^:private session (atom nil)) ; {:transport t :backend b}

(defonce ^:private hooks-installed (atom false))

(defn close!
  "Close the port and clear the port state. Safe from any thread."
  []
  (let [[old _] (reset-vals! session nil)]
    (when-let [t (:transport old)]
      (try (tr/close! t) (catch Throwable _ nil))))
  (state/midi-ui-assoc! :port-state nil :port-message nil)
  nil)

(defn close-async!
  "Close the port off the calling thread."
  []
  (future (close!))
  nil)

(defn- install-hooks!
  "Close the port on JVM exit, on disconnect and on leaving the MIDI
  section. Install once."
  []
  (when (compare-and-set! hooks-installed false true)
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable close!))
    (add-watch state/*state ::midi-session
               (fn [_ _ old new]
                 (when (and @session
                            (or (and (not= :disconnected (get-in old [:connection :status]))
                                     (= :disconnected (get-in new [:connection :status])))
                                (and (= :midi (:active-section old))
                                     (not= :midi (:active-section new)))))
                   (close-async!))))))

(defn- run-async!
  "Run `f` in a future while the busy flag is set. Skip when busy. A
  throwable becomes the status message."
  [label f]
  (when (state/midi-ui-try-busy!)
    (future
      (try
        (f)
        (catch Throwable t
          (state/midi-ui-assoc!
           :status-msg (str label " failed: " (or (.getMessage t) (str (class t))))))
        (finally
          (state/midi-ui-assoc! :busy false))))
    true))

(defn- usable-backend
  "The SysEx backend when the selection rule allows it, else nil."
  []
  (let [s      @state/*state
        choice (cc/backend-choice (:midi-ui s) (:config s))]
    (when (= :sysex (:backend choice))
      (:backend @session))))

(defn- no-backend! []
  (state/midi-ui-assoc! :status-msg "No usable MIDI backend: check the port line."))

(defn- failed-text [label r]
  (str label " failed: " (name (or (:error r) :unknown))))


;;; Port

(defn- refresh-body!
  [wanted]
  (close!)
  (let [t     (tr/javax-transport)
        ports (tr/list-ports t)
        port  (or (first (filter #(= wanted (:label %)) ports)) (first ports))
        res   (tr/open! t port)]
    (if (= :open (:state res))
      (do (reset! session {:transport t :backend (be/sysex-backend t)})
          (install-hooks!))
      (try (tr/close! t) (catch Throwable _ nil)))
    (state/midi-ui-assoc! :ports ports
                          :port-label (:label port)
                          :port-state (:state res)
                          :port-message (:message res)
                          :status-msg nil)))

(defn refresh-ports!
  "List ports and open the selected one (first when none selected)."
  []
  (run-async! "Port refresh"
              #(refresh-body! (:port-label (:midi-ui @state/*state)))))

(defn select-port!
  "Select a port by label and open it."
  [label]
  (state/midi-ui-assoc! :port-label label)
  (refresh-ports!))

(defn set-tab!
  "Switch the MIDI sub-tab. CC MAP and PATCHES open the port, STATE closes it."
  [tab]
  (state/midi-ui-assoc! :tab tab)
  (if (cc/sysex-tabs tab)
    (refresh-ports!)
    (close-async!)))


;;; Map operations

(defn edit!
  "Store the text of a row field. Text equal to the board value drops
  the edit."
  [id text]
  (state/midi-ui-update!
   (fn [m]
     (let [v    (get-in m [:entries id])
           base (if (some? v) (str v) "")]
       (-> m
           (update :edits (fn [e] (if (= text base) (dissoc e id) (assoc e id text))))
           (update :row-status dissoc id)))))
  nil)

(defn read!
  "Read the whole map from the board."
  []
  (run-async!
   "READ"
   (fn []
     (if-let [b (usable-backend)]
       (let [r (be/ccmap-read! b)]
         (if-let [e (:entries r)]
           (state/midi-ui-assoc! :entries e :edits {} :row-status {}
                                 :status-msg "Map read.")
           (state/midi-ui-assoc! :status-msg (failed-text "READ" r))))
       (no-backend!)))))

(defn set-row!
  "Send the edited value of one row."
  [id]
  (let [text (get-in @state/*state [:midi-ui :edits id])]
    (when (some? text)
      (let [p (cc/parse-cc text)]
        (if (:error p)
          (state/midi-ui-update! assoc-in [:row-status id] (:error p))
          (run-async!
           "SET"
           (fn []
             (if-let [b (usable-backend)]
               (let [r (be/ccmap-set! b id (:number p))]
                 (if (:ok r)
                   (state/midi-ui-update!
                    (fn [m] (-> m
                                (assoc-in [:entries id] (:number p))
                                (update :edits dissoc id)
                                (assoc-in [:row-status id] :ok))))
                   (state/midi-ui-update! assoc-in [:row-status id] (:error r))))
               (no-backend!)))))))))

(defn reset-map!
  "Send RESET with mode 0 (defaults) or 1 (clear), then show the new map."
  [mode]
  (run-async!
   "RESET"
   (fn []
     (if-let [b (usable-backend)]
       (let [r (be/ccmap-reset! b mode)]
         (if-let [e (:entries r)]
           (state/midi-ui-assoc! :entries e :edits {} :row-status {}
                                 :status-msg "Map reset.")
           (state/midi-ui-assoc! :status-msg (failed-text "RESET" r))))
       (no-backend!)))))


;;; Presets

(defn load-preset!
  "Read a preset file and keep its plan for APPLY. Sends nothing."
  [file]
  (future
    (try
      (let [r (files/parse-preset (slurp file))]
        (if (:plan r)
          (state/midi-ui-assoc! :preset {:file (.getName ^java.io.File file)
                                         :plan (:plan r)}
                                :status-msg nil)
          (state/midi-ui-assoc! :preset nil
                                :status-msg (cc/preset-error-text r))))
      (catch Throwable t
        (state/midi-ui-assoc! :status-msg
                              (str "Preset read failed: " (or (.getMessage t) (str (class t))))))))
  nil)

(defn save-preset!
  "Write the current map as a preset file."
  [file]
  (future
    (try
      (spit file (files/preset-json (:entries (:midi-ui @state/*state))))
      (state/midi-ui-assoc! :status-msg
                            (str "Preset saved to " (.getName ^java.io.File file)))
      (catch Throwable t
        (state/midi-ui-assoc! :status-msg
                              (str "Preset save failed: " (or (.getMessage t) (str (class t))))))))
  nil)

(defn apply-preset!
  "Clear the map, then set the preset ids in ascending order. Stop at the
  first refusal. Read the map again at the end."
  []
  (when-let [plan (get-in @state/*state [:midi-ui :preset :plan])]
    (run-async!
     "APPLY"
     (fn []
       (if-let [b (usable-backend)]
         (let [r (be/ccmap-reset! b sx/reset-clear)]
           (if-not (:entries r)
             (state/midi-ui-assoc! :status-msg (failed-text "APPLY (clear)" r))
             (let [fail (reduce (fn [_ [id n]]
                                  (let [r (be/ccmap-set! b id n)]
                                    (when-not (:ok r)
                                      (reduced {:id id :error (:error r)}))))
                                nil
                                (sort plan))
                   r2   (be/ccmap-read! b)]
               (state/midi-ui-update!
                (fn [m]
                  (cond-> (assoc m
                                 :edits {}
                                 :row-status (if fail {(:id fail) (:error fail)} {})
                                 :status-msg (if fail
                                               (format "APPLY stopped at id %d: %s"
                                                       (:id fail) (cc/status-text (:error fail)))
                                               (format "Preset applied: %d ids." (count plan))))
                    (:entries r2) (assoc :entries (:entries r2))))))))
         (no-backend!))))))


;;; Patches (SID, FM OPL, arp tables)

(defn- patch-async!
  "Run `f` (backend -> result map) in a future while the busy flag is set
  and pass the result to `on-done`. Skip and return nil when busy. A
  missing backend gives {:error :no-backend}, a throwable {:error :exception
  :message m}."
  [f on-done]
  (when (state/midi-ui-try-busy!)
    (future
      (try
        (on-done (if-let [b (usable-backend)]
                   (f b)
                   {:error :no-backend}))
        (catch Throwable t
          (try (on-done {:error :exception
                         :message (or (.getMessage t) (str (class t)))})
               (catch Throwable _ nil)))
        (finally
          (state/midi-ui-assoc! :busy false))))))

(defn read-patch!
  "Read one slot of a kind (:sid :fmopl :arp) and pass {:index :data} or
  {:error kw} to on-done. Return the future, nil when busy."
  [kind index on-done]
  (patch-async! #(be/patch-read! % kind index) on-done))

(defn read-all-patches!
  "Read every slot of a kind and pass {:entries {index data}} or {:error kw}
  to on-done."
  [kind on-done]
  (patch-async! #(be/patch-read-all! % kind) on-done))

(defn write-patch!
  "Write data into a slot (RAM only), read it back and pass {:ok true :data d}
  or {:error kw} to on-done."
  [kind index data on-done]
  (patch-async! #(be/patch-write! % kind index data) on-done))

(defn capture-patch!
  "Capture the live state of a channel (0-15) into a slot of kind :sid or
  :fmopl, then pass the read back to on-done."
  [kind channel index on-done]
  (patch-async! #(be/patch-capture! % kind channel index) on-done))

(defn write-patches!
  "Write items [{:kind :index :data}] in order, stopping at the first
  failure. Pass {:ok n} or {:error kw :at i :kind k} to on-done."
  [items on-done]
  (patch-async!
   (fn [b]
     (loop [[{:keys [kind index data]} & more :as xs] (seq items) n 0]
       (if (empty? xs)
         {:ok n}
         (let [r (be/patch-write! b kind index data)]
           (if (:ok r)
             (recur more (inc n))
             (assoc r :at index :kind kind))))))
   on-done))
