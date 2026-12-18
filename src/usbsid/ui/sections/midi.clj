;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; midi.clj (Configtool)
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

(ns usbsid.ui.sections.midi
  "MIDI section, state commands and the C64 MIDI app"
  (:require
   [usbsid.config-model :as model]
   [usbsid.ui.sections.common :as common]
   [usbsid.ui.sections.midi-ccmap :as ccmap]
   [usbsid.ui.sections.midi-patches :as patches]
   [usbsid.ui.widgets :as w]))


;;; Pure helpers

(def app-items
  "C64 MIDI app choices, key is the value stored in [:midi :emulator-app]."
  [{:key 0 :label "Cynthcart"}
   {:key 1 :label "SID SYNTH"}])

(defn label->app
  "App key for a combo label, nil when unknown."
  [label]
  (some (fn [{:keys [key] :as item}] (when (= label (:label item)) key))
        app-items))

(defn midi-reason
  "Why the MIDI controls are blocked, nil when usable. Return one of
   :disconnected, :fw-too-old, :midi-disabled."
  [connection config]
  (cond
    (not= :connected (:status connection))      :disconnected
    (not (model/supports? connection :midi-state)) :fw-too-old
    (not (get-in config [:midi :enabled]))      :midi-disabled
    :else                                       nil))

(defn reason-text
  "Text for a reason keyword, nil for nil."
  [reason]
  (case reason
    :disconnected  "Connect a board to use the MIDI controls."
    :fw-too-old    "Firmware too old: MIDI state needs firmware 0.8.0 or newer."
    :midi-disabled "MIDI is disabled: enable MIDI in FEATURES, then save the config."
    nil))

(defn popup-needed?
  "True when app choice changed and the user did not opt out."
  [old-app new-app opted-out?]
  (boolean (and (some? new-app)
                (not= old-app new-app)
                (not opted-out?))))

(defn uart-reason
  "Why the MIDI UART in controls are blocked, nil when usable. Return one of
   :disconnected, :unsupported, :clock-link."
  [connection config]
  (cond
    (not= :connected (:status connection))                 :disconnected
    (not (get-in config [:midi-uart :supported]))          :unsupported
    (and (not (get-in config [:midi-uart :enabled]))
         (model/midi-uart-blocked? config))                :clock-link
    :else                                                  nil))

(defn uart-reason-text
  "Text for a UART reason keyword, nil for nil."
  [reason]
  (case reason
    :disconnected "Connect a board to use MIDI UART in."
    :unsupported  "This board or firmware has no MIDI UART in (RP2350A only)."
    :clock-link   "Clock link uses GPIO 17: turn off clock link or pick another GPIO."
    nil))

(defn uart-pin
  "GPIO shown for MIDI UART in: stored pin when valid for the PCB, else the
   first valid pin."
  [config pcbver]
  (let [valid (model/midi-uart-gpios pcbver)
        pin   (get-in config [:midi-uart :gpio])]
    (if (some #{pin} valid) pin (first valid))))

(def app-popup-text
  (str "The C64 MIDI app is set in RAM only.\n"
       "SAVE CFG keeps it in flash.\n"
       "It applies on the next START or RESTART."))


;;; Descriptions and popups

(def intro-text
  (str "MIDI settings stored on the board: channels, patches, arpeggiator "
       "tables and the CC map. STATE loads, saves and resets them, CC MAP "
       "edits the controller numbers, PATCHES edits SID, FM OPL and arp "
       "patches. The C64 MIDI app is a synth that runs "
       "on the board's built-in C64 emulator."))

(def state-desc
  (str "The MIDI state lives in RAM while the board runs. SAVE STATE keeps it "
       "in flash for the next power-up."))

(def load-hover
  (str "LOAD STATE:\nload the saved MIDI state from flash into RAM. "
       "Discards RAM changes you have not saved."))

(def save-hover
  (str "SAVE STATE:\nwrite the current MIDI state (channels, patches, arp "
       "tables, CC map) from RAM to flash so it survives a power cycle."))

(def reset-hover
  (str "RESET STATE:\nset the MIDI state back to firmware defaults and erase "
       "its flash slots. Cannot be undone."))

(def app-desc
  (str "Choose which C64 synth the board runs, then START, STOP or RESTART "
       "it. The choice is kept in RAM until SAVE CFG stores it in flash."))

(def start-hover
  (str "START APP:\nstart the selected C64 MIDI app on the board's emulator. "
       "A running app is stopped first."))

(def stop-hover
  "STOP APP:\nstop the running C64 MIDI app.")

(def restart-hover
  (str "RESTART APP:\nstop and start the C64 MIDI app again. Use it after "
       "changing the app, which otherwise applies on the next start."))

(def uart-desc
  (str "Receive MIDI over a 5 pin DIN input wired to a GPIO. Changing this "
       "saves the configuration and reboots the board."))

(def uart-hover
  "MIDI UART IN:\nturn the hardware MIDI input on or off. Changing it saves the configuration and reboots the board.")

(def tab-hovers
  {:state "STATE:\nload, save or reset the MIDI state and control the C64 MIDI app."
   :ccmap "CC MAP:\nview and change which MIDI controller (CC) number drives which SID parameter."
   :patches "PATCHES:\nread, edit, write and capture SID patches, FM OPL patches and arp tables, and keep them in files."})


;;; Section

(defn midi-section
  "MIDI state and C64 app controls"
  [{:keys [config connection midi-ui hover-popup]}]
  (let [tab      (:tab midi-ui)
        ccmap?   (= :ccmap tab)
        patches? (= :patches tab)
        sysex?   (or ccmap? patches?)
        reason   (midi-reason connection config)
        off?     (some? reason)
        app-ok?  (model/supports? connection :c64-app)
        uart-ok? (and (= :connected (:status connection))
                      (get-in config [:midi-uart :supported]))
        uart-reason (uart-reason connection config)
        uart-off?   (some? uart-reason)
        uart-pin    (uart-pin config (:pcb-version connection))
        hb       (fn [k text label ev opts]
                   (w/c64-hover-button hover-popup [:midi k] text label ev opts))]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :padding     {:top 8 :right 8 :bottom 8 :left 8}
     :children
     (cond->
      [(w/c64-header "MIDI")
       (w/c64-desc intro-text)
       (ccmap/tab-row (if sysex? tab :state)
                      {:hover-popup hover-popup :hovers tab-hovers})]
       (and reason (not sysex?))
       (conj (w/c64-label (reason-text reason)
                          {:style-class ["c64-warning-text" "c64-text-wrap"]}))
       ccmap?
       (into (ccmap/ccmap-children {:midi-ui     midi-ui
                                   :config      config
                                   :hover-popup hover-popup}))
       patches?
       (into (patches/patches-children {:midi-ui     midi-ui
                                        :config      config
                                        :hover-popup hover-popup}))
       (and uart-ok? (not sysex?))
       (into
        [(w/c64-separator)
         (w/c64-header "MIDI UART IN")
         (w/c64-desc uart-desc)
         (w/c64-form-row "Enabled"
                         (common/toggles
                          :onoff
                          {:fx/type     :toggle-button
                           :text        (if (get-in config [:midi-uart :enabled]) "ON " "OFF")
                           :selected    (get-in config [:midi-uart :enabled])
                           :on-action   {:event/type :set-midi-uart
                                         :enabled    (not (get-in config [:midi-uart :enabled]))
                                         :gpio       uart-pin}
                           :style-class "c64-toggle"}
                          {:hover-popup hover-popup
                           :hover-text  "Disable or enable Midi UART in"
                           :popup-key   [:midi-uart :enabled]}))
         (w/c64-form-row "GPIO"
                         (w/c64-combo (mapv (fn [n] {:key n :label (str n)})
                                            (model/midi-uart-gpios (:pcb-version connection)))
                                      uart-pin
                                      {:event/type :set-midi-uart-pin}
                                      :disabled uart-off?))])
       (and uart-ok? uart-reason (not sysex?))
       (conj (w/c64-label (uart-reason-text uart-reason)
                          {:style-class ["c64-warning-text" "c64-text-wrap"]}))
       (not sysex?)
       (into
        [(w/c64-separator)
         (w/c64-header "MIDI STATE")
         (w/c64-desc state-desc)
         {:fx/type     :h-box
          :style-class "c64-hbox"
          :spacing     6
          :children
          [(hb :load-state load-hover "LOAD STATE" {:event/type :midi-load-state}
               {:disabled off?})
           (hb :save-state save-hover "SAVE STATE" {:event/type :midi-save-state}
               {:disabled off?})
           (hb :reset-state reset-hover "RESET STATE" {:event/type :midi-reset-state}
               {:disabled    off?
                :style-class "c64-button-danger"})]}])
       (and app-ok? (not sysex?))
       (into
        [(w/c64-separator)
         (w/c64-header "C64 MIDI APP")
         (w/c64-desc app-desc)
         (w/c64-form-row "App"
                         (w/c64-combo app-items
                                      (get-in config [:midi :emulator-app] 0)
                                      {:event/type :midi-app-selected}
                                      :disabled off?))
         {:fx/type     :h-box
          :style-class "c64-hbox"
          :spacing     6
          :children
          [(hb :app-start start-hover "START" {:event/type :midi-app-start}
               {:disabled off?})
           (hb :app-stop stop-hover "STOP" {:event/type :midi-app-stop}
               {:disabled off?})
           (hb :app-restart restart-hover "RESTART" {:event/type :midi-app-restart}
               {:disabled off?})]}]))}))
