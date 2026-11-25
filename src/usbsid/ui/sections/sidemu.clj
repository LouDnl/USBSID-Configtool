;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; sidemu.clj (Configtool)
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


(ns usbsid.ui.sections.sidemu
  "SIDEmu section: the clone shell plus the mixer and misc settings"
  (:require
   [usbsid.sid.sidemu-plan :as plan]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.sections.clone-settings :as settings]))

(def intro-text
  (str "Changes are live in the chip RAM, Sync stores them in the chip flash. "
       "Switching an oscillator off mutes its voice. Set the SID model with "
       "the SID type row above. Changed settings carry a *."))

(defn settings-view
  "Return the settings node of the clone shell. `ctx` is the map of
  `clone-section`'s `:settings-view`."
  [ctx]
  (settings/settings-view
   {:items       plan/items
    :values-fn   plan/values
    :intro       intro-text
    :read-hover  "Read the model, the mixer and the misc settings."
    :apply-hover (str "Write the changed settings to the chip RAM and read "
                      "them back.")
    :sid-title   (constantly "LIVE SETTINGS")}
   ctx))

(defn sidemu-section
  "Return the SIDEmu section."
  [{:keys [config connection hover-popup clone-ui]}]
  (s-clone/clone-section
   {:chip-key      :sidemu
    :config        config
    :connection    connection
    :clone-ui      clone-ui
    :hover-popup   hover-popup
    :settings-view settings-view}))
