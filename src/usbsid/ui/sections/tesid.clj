;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; tesid.clj (Configtool)
;; This file is part of USBSID-Configtool (https://github.com/LouDnl/USBSID-Configtool)
;; File author: Thomas Jansson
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

(ns usbsid.ui.sections.tesid
  "TESID section: the clone shell with SID type, sync and the write only
  settings"
  (:require
   [usbsid.sid.tesid-plan :as plan]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.widgets :as w]))

(def intro-text
  (str "Set 6581 or 8580 with the SID type row above. TESID R2 cannot be read "
       "back: the board sends the SID type at boot and on config apply, a "
       "change is not verified."))

(def settings-text
  (str "The settings below are write only and lost at power off. APPLY LIVE "
       "sends all of them, the rows show what this tool sent last, not what "
       "the chip runs."))

(defn shown-values
  "Return the value map of the rows of `entry`: staged values over the last
  sent ones over the power-up defaults."
  [entry]
  (merge plan/defaults (:tesid-sent entry) (:tesid-staged entry)))

(defn- item-row
  [{:keys [chip-key socket-key busy? sent shown]} {:keys [id label labels]}]
  (let [v (get shown id)]
    (w/c64-narrow-row
     (str label (when (not= v (get sent id)) " *"))
     (w/c64-combo (vec (map-indexed (fn [i l] {:key i :label l}) labels))
                  v
                  {:event/type :tesid-stage :section chip-key :socket socket-key :item id}
                  :disabled busy?))))

(defn settings-view
  "Return a settings node of the clone shell. `ctx` is the map of
  `clone-section`'s `:settings-view`."
  [{:keys [chip-key socket-key entry busy? hover-popup]}]
  (let [sent    (merge plan/defaults (:tesid-sent entry))
        row-ctx {:chip-key chip-key :socket-key socket-key :busy? busy?
                 :sent sent :shown (shown-values entry)}]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :children
     (into
      [(w/c64-desc intro-text)
       (w/c64-desc settings-text)
       (w/c64-hover-button hover-popup [:clone chip-key :write]
                           "Send filter mode and alternate waveforms to the chip, not verified."
                           "APPLY LIVE"
                           {:event/type :tesid-apply :section chip-key :socket socket-key}
                           {:disabled (boolean busy?) :style-class "c64-button-primary"})
       (w/c64-header "SETTINGS")]
      (map #(item-row row-ctx %))
      plan/items)}))

(defn tesid-section
  "Return the TESID section."
  [{:keys [config connection hover-popup clone-ui]}]
  (s-clone/clone-section
   {:chip-key      :tesid
    :config        config
    :connection    connection
    :clone-ui      clone-ui
    :hover-popup   hover-popup
    :settings-view settings-view}))
