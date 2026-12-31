;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; skpico.clj (Configtool)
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


(ns usbsid.ui.sections.skpico
  "SIDKick-pico section: the clone shell plus profile settings and their
  warnings"
  (:require
   [usbsid.sid.skpico-plan :as plan]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.sections.clone-settings :as settings]
   [usbsid.ui.widgets :as w]))

(def intro-text
  (str "Changes are live in the chip RAM, Sync stores them in the chip flash. "
       "Set a 6581, 8580 or 8580 DigiBoost type with the SID type row above. "
       "Changed settings carry a *."))

(def u64-intro-text
  "SID 2 off and pseudo stereo are set below.")

(defn- warning [text]
  (w/c64-label text {:style-class ["c64-warning-text" "c64-text-wrap"]}))

(defn settings-view
  "Return a settings node of the clone shell. `ctx` is the map of
  `clone-section`'s `:settings-view`. Its item table follows a firmware line
  of the read profile."
  [{:keys [config socket-key entry] :as ctx}]
  (let [image (get-in entry [:values :raw 1])
        node  (settings/settings-view
               {:items       (plan/items-for image)
                :values-fn   plan/values
                :intro       (cond-> intro-text
                               (:u64 image) (str " " u64-intro-text))
                :read-hover  "Read the firmware version and the profile."
                :apply-hover (str "Write the profile with the changed settings "
                                  "to the chip RAM and read it back.")
                :defaults-hover (str "Fill in the default volume, digiboost, panning, balance "
                                     "and digi detect, press APPLY LIVE to write them. "
                                     "SID types, SID 2 io line, clock and paddle settings stay.")
                :sid-title   (constantly "CHIP PROFILE")}
               ctx)
        warns (plan/warnings image (get-in entry [:staged 1])
                             (true? (get-in config [socket-key :dualsid])))]
    ;; Warnings sit below an intro and the action row
    (update node :children
            (fn [children]
              (let [[head tail] (split-at 2 children)]
                (vec (concat head (map warning warns) tail)))))))

(defn skpico-section
  "Return the SIDKick-pico section."
  [{:keys [config connection hover-popup clone-ui]}]
  (s-clone/clone-section
   {:chip-key      :skpico
    :config        config
    :connection    connection
    :clone-ui      clone-ui
    :hover-popup   hover-popup
    :settings-view settings-view}))
