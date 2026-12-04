;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; armsid.clj (Configtool)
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


(ns usbsid.ui.sections.armsid
  "ARMSID and ARM2SID section: the clone shell, filter settings and
  read only ARM2SID emulation mode and address map"
  (:require
   [usbsid.sid.armsid-plan :as plan]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.sections.clone-settings :as settings]
   [usbsid.ui.widgets :as w]))

(def intro-text
  (str "Filter changes go to the chip RAM and are lost at power-off, nothing "
       "is written to the chip flash. Set the SID type with the SID type row "
       "above. Changed settings carry a *."))

(def ^:private channel-titles
  {1 "LEFT CHANNEL (SID 1)", 2 "RIGHT CHANNEL (SID 2)"})

(def memory-text
  (str "Read through SID 1, shown as the vendor configurator shows them for the "
       "emulation mode and pin connection. On pin connection socket SID/1 is "
       "map0 and SID/2 (the other socket) is map4. These settings are never written."))

(defn- memory-view
  "Return a read only memory map node of SID 1 image `image`, nil without
  a memory reply."
  [image]
  (when-let [rows (seq (plan/memory-rows image))]
    (let [note (plan/memory-note image)]
      {:fx/type     :v-box
       :style-class "c64-vbox"
       :spacing     6
       :children
       (cond-> (into [(w/c64-header "EMULATION AND ADDRESS MAP")
                      (w/c64-desc memory-text)]
                     (map (fn [{:keys [label text]}]
                            (w/c64-narrow-row label (w/c64-label text {:style-class ["c64-label-dim" "c64-text-wrap"]}))))
                     rows)
         note (conj (w/c64-desc (str "Note: " note))))})))

(defn settings-view
  "Return a settings node of the clone shell. `ctx` is the map of
  `clone-section`'s `:settings-view`."
  [{:keys [chip-key entry] :as ctx}]
  (let [node   (settings/settings-view
                {:items       plan/items
                 :values-fn   plan/values
                 :intro       intro-text
                 :read-hover  (if (= :arm2sid chip-key)
                                (str "Read the mode, the filter settings, the firmware "
                                     "version, the emulation mode and the address map.")
                                "Read the mode, the filter settings and the firmware version.")
                 :apply-hover (str "Write all four filter settings to the chip RAM and read "
                                   "them back. Nothing is written to the chip flash.")
                 :sid-title   (if (= :arm2sid chip-key)
                                channel-titles
                                (constantly "LIVE SETTINGS"))}
                ctx)
        raws   (get-in entry [:values :raw])
        notes  (for [sid [1 2]
                     :let [note (plan/filter-note (get raws sid))]
                     :when note]
                 (w/c64-desc (format "Note: SID %d %s" sid note)))
        memory (when (= :arm2sid chip-key)
                 (memory-view (get raws 1)))]
    (cond-> node
      (seq notes) (update :children #(into (vec %) notes))
      memory      (update :children #(conj (vec %) memory)))))

(defn armsid-section
  "Return the section of `:chip-key` `:armsid` or `:arm2sid`."
  [{:keys [chip-key config connection hover-popup clone-ui]}]
  (s-clone/clone-section
   {:chip-key      chip-key
    :config        config
    :connection    connection
    :clone-ui      clone-ui
    :hover-popup   hover-popup
    :settings-view settings-view}))
