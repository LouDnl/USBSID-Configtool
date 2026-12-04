;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; midi_ccmap.clj (Configtool)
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

(ns usbsid.ui.sections.midi-ccmap
  "MIDI section sub-tabs and the CC MAP tab. Pure helpers plus view fns."
  (:require
   [clojure.string :as string]
   [usbsid.midi.backend :as backend]
   [usbsid.midi.sysex :as sx]
   [usbsid.ui.widgets :as w]))


;;; Pure helpers

(def tabs
  "Sub-tab row of the MIDI section."
  [{:key :state :label "STATE"}
   {:key :ccmap :label "CC MAP"}
   {:key :patches :label "PATCHES"}])

(def sysex-tabs
  "Tabs that talk SysEx to a board and need the MIDI port open."
  #{:ccmap :patches})

(def warn-ccs
  "CC numbers with a standard MIDI meaning."
  #{0 1 6 32 38 64 98 99 100 101})

(defn port-state-text
  "Label text for a transport state keyword."
  [port-state]
  (case port-state
    :open        "open"
    :busy        "busy"
    :missing     "missing"
    :unavailable "unavailable"
    "closed"))

(defn backend-choice
  "Select a data backend for the current UI state and config."
  [midi-ui config]
  (backend/select-backend
   {:cdc-ccmap?       false
    :midi-port-found? (= :open (:port-state midi-ui))
    :midi-enabled?    (boolean (get-in config [:midi :enabled]))}))

(defn blocked-text
  "Reason line for SysEx tabs, nil when the backend is usable. A port
  problem wins over the backend reason."
  [midi-ui config]
  (let [{:keys [backend reason]} (backend-choice midi-ui config)]
    (cond
      (some? backend) nil
      (= :busy (:port-state midi-ui))
      "MIDI port is busy: close the other program using it, then press REFRESH."
      (= :missing (:port-state midi-ui))
      "No USBSID MIDI port found: connect the board, then press REFRESH."
      (= :unavailable (:port-state midi-ui))
      (str "MIDI port unavailable"
           (when-let [m (:port-message midi-ui)] (str ": " m)) ".")
      (= :midi-disabled reason)
      "MIDI is disabled: enable MIDI in FEATURES, then save the config."
      (= :no-midi-port reason)
      "No USBSID MIDI port open: press REFRESH."
      :else
      "No MIDI route for the CC map: enable MIDI and connect the board.")))

(defn parse-cc
  "Parse the text of a CC field. Return {:number n} (nil for blank, which
  unassigns) or {:error :bad-number}."
  [text]
  (let [t (string/trim (or text ""))]
    (cond
      (string/blank? t)            {:number nil}
      (re-matches #"\d{1,3}" t)    {:number (Long/parseLong t)}
      :else                        {:error :bad-number})))

(defn rows
  "Build 52 editable row maps from the entries map (id -> number or
  nil), an edits map (id -> text) and a row status map (id -> kw)."
  [entries edits row-status]
  (mapv (fn [id]
          (let [value (get entries id)
                base  (if (some? value) (str value) "")
                text  (if (contains? edits id) (get edits id) base)]
            {:id     id
             :name   (nth sx/id-names id)
             :value  value
             :text   text
             :dirty? (not= text base)
             :status (get row-status id)}))
        (range sx/remap-count)))

(defn fixed-rows
  "Build the read only rows for ids 52-63."
  [entries]
  (mapv (fn [id] {:id id :name (nth sx/id-names id) :value (get entries id)})
        (range sx/remap-count sx/fn-count)))

(defn status-text
  "Text for a row status keyword, nil for nil."
  [status]
  (case status
    nil              nil
    :ok              "set"
    :refused-by-board "refused by board"
    :no-reply        "no reply from board"
    :read-failed     "map not read yet: press READ"
    :bad-number      "CC must be a number 0-116"
    :reserved-number "CC 117-119 is reserved"
    :duplicate       "CC already used by another id"
    :fixed-id        "id is fixed"
    :bad-id          "bad id"
    :not-implemented "not supported by this backend"
    (name status)))

(defn row-note
  "Text shown at the end of a row: its status, else a warning for CCs
  with a standard MIDI meaning, else nil."
  [{:keys [status text]}]
  (or (status-text status)
      (when-let [n (:number (parse-cc text))]
        (when (warn-ccs n) "note: standard MIDI CC"))))

(defn preset-error-text
  "Text for a parse-preset error map."
  [{:keys [error name]}]
  (case error
    :bad-json        "Preset file is not valid JSON."
    :not-a-preset    "File is not a usbsid-ccmap version 1 preset."
    :unknown-name    (str "Preset has an unknown id name: " name)
    :illegal-number  (str "Preset has an illegal CC number for " name)
    :duplicate       (str "Preset assigns a CC number twice, at " name)
    "Preset could not be read."))

(defn preset-summary
  "One line describing a loaded preset {:file :plan}, nil for nil."
  [preset]
  (when preset
    (format "Preset %s: %d ids assigned." (:file preset) (count (:plan preset)))))


;;; Descriptions and popups

(def ccmap-intro
  (str "The CC map decides which MIDI controller (CC) number controls which "
       "SID parameter. Pick the board's MIDI port, press READ, edit a number "
       "and press SET on its row. Ids 52-63 are fixed and cannot change."))

(def refresh-hover
  "REFRESH:\nlook for MIDI ports again, for example after plugging in the board.")

(def read-hover
  "READ:\nread the CC map from the board into the list below.")

(def set-hover
  "SET:\nsend this row's CC number to the board (RAM only). Use an empty value to unassign it.")

(def defaults-hover
  "RESET DEFAULTS:\nset every remappable id on the board back to its firmware default CC number.")

(def clear-hover
  "CLEAR ALL:\nunassign every remappable id on the board, so none of them answers to a CC number.")

(def preset-save-hover
  "SAVE PRESET:\nwrite the CC map you read to a preset file (JSON) on this computer.")

(def preset-load-hover
  "LOAD PRESET:\nopen a preset file. Nothing is sent to the board until you press APPLY PRESET.")

(def preset-apply-hover
  "APPLY PRESET:\nsend the loaded preset to the board (RAM only).")


;;; View

(defn tab-row
  "STATE / CC MAP / PATCHES buttons, the active one is highlighted. The optional map
   holds :hover-popup and :hovers (tab key to popup text)."
  ([active] (tab-row active {}))
  ([active {:keys [hover-popup hovers]}]
   {:fx/type     :h-box
    :style-class "c64-hbox"
    :spacing     6
    :children
    (mapv (fn [{:keys [key label]}]
            (let [btn (w/c64-button label {:event/type :midi-tab :tab key}
                                    {:style-class (if (= key active)
                                                    "c64-button-primary"
                                                    "c64-button")})]
              (if-let [t (get hovers key)]
                (w/c64-hover hover-popup [:midi-tab key] t btn)
                btn)))
          tabs)}))

(defn port-header
  "Port selector row: combo, REFRESH and the port state."
  [{:keys [ports port-label port-state busy] :as _midi-ui} hover-popup]
  {:fx/type     :h-box
   :style-class "c64-hbox"
   :spacing     6
   :children
   [(w/c64-label "MIDI port")
    (w/c64-combo (mapv (fn [p] {:key (:label p) :label (:label p)}) ports)
                 port-label
                 {:event/type :midi-port-selected}
                 :disabled (boolean busy))
    (w/c64-hover-button hover-popup [:ccmap :refresh] refresh-hover
                        "REFRESH" {:event/type :midi-ports-refresh}
                        {:disabled (boolean busy)})
    (w/c64-label (port-state-text port-state) {:style-class ["c64-label" "c64-text-wrap"]})]})

(defn- edit-row
  [hover-popup off? {:keys [id name text dirty?] :as row}]
  {:fx/type     :h-box
   :style-class "c64-hbox"
   :spacing     6
   :children
   [(w/c64-label (format "%2d" id) {:dim true})
    {:fx/type   :label
     :text      name
     :min-width 60
     :style-class "c64-label"}
    {:fx/type          :text-field
     :style-class      "c64-text-field"
     :pref-column-count 4
     :text             text
     :disable          off?
     :on-text-changed  {:event/type :ccmap-edit :id id}}
    (w/c64-hover-button hover-popup [:ccmap :set id] set-hover "SET" {:event/type :ccmap-set :id id}
                        {:disabled (or off? (not dirty?))})
    (w/c64-label (or (row-note row) "")
                 {:style-class ["c64-warning-text" "c64-text-wrap"]})]})

(defn- fixed-row
  [{:keys [id name value]}]
  (w/c64-label (format "%2d  %-6s %s" id name (if (some? value) value "-"))
               {:dim true}))

(defn ccmap-children
  "Children of the MIDI section for its CC MAP tab."
  [{:keys [midi-ui config hover-popup]}]
  (let [blocked (blocked-text midi-ui config)
        busy?   (boolean (:busy midi-ui))
        off?    (or (some? blocked) busy?)
        entries (:entries midi-ui)
        preset  (:preset midi-ui)
        hb      (fn [k text label ev opts]
                  (w/c64-hover-button hover-popup [:ccmap k] text label ev opts))]
    (cond->
     [(w/c64-desc ccmap-intro)
     (port-header midi-ui hover-popup)]
      blocked
      (conj (w/c64-label blocked {:style-class ["c64-warning-text" "c64-text-wrap"]}))
      (:status-msg midi-ui)
      (conj (w/c64-label (:status-msg midi-ui) {:style-class ["c64-label" "c64-text-wrap"]}))
      :always
      (into
       [(w/c64-separator)
        (w/c64-header "CC MAP")
        (w/c64-desc "Edits are RAM only: use STATE > SAVE STATE to keep them in flash.")
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(hb :read read-hover "READ" {:event/type :ccmap-read} {:disabled off?})
          (hb :defaults defaults-hover "RESET DEFAULTS" {:event/type :ccmap-reset :mode sx/reset-defaults}
               {:disabled off? :style-class "c64-button-danger"})
          (hb :clear clear-hover "CLEAR ALL" {:event/type :ccmap-reset :mode sx/reset-clear}
               {:disabled off? :style-class "c64-button-danger"})
          (hb :preset-save preset-save-hover "SAVE PRESET" {:event/type :ccmap-preset-save}
               {:disabled (or busy? (nil? entries))})
          (hb :preset-load preset-load-hover "LOAD PRESET" {:event/type :ccmap-preset-load}
               {:disabled busy?})]}])
      preset
      (into
       [(w/c64-label (preset-summary preset) {:style-class ["c64-label" "c64-text-wrap"]})
        (hb :preset-apply preset-apply-hover "APPLY PRESET" {:event/type :ccmap-preset-apply}
             {:disabled off?})])
      (some? entries)
      (into
       (concat
        [(w/c64-separator)
         (w/c64-header "REMAPPABLE IDS 0-51")]
        (map #(edit-row hover-popup off? %)
             (rows entries (:edits midi-ui) (:row-status midi-ui)))
        [(w/c64-separator)
         (w/c64-header "FIXED IDS 52-63")]
        (map fixed-row (fixed-rows entries)))))))
