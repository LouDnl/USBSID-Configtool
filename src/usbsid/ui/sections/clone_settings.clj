;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; clone_settings.clj (Configtool)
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


(ns usbsid.ui.sections.clone-settings
  "Setting rows of a clone chip driven by an item table, for a
  `:settings-view` slot of the clone shell. Read state data only, no device
  I/O."
  (:require
   [usbsid.sid.items :as items]
   [usbsid.ui.widgets :as w]))

(defn- value-row
  [label text]
  (w/c64-narrow-row label (w/c64-label text {:style-class ["c64-label-dim" "c64-text-wrap"]})))

(defn- item-row
  "Return the row of one setting of SID `sid`: a label, combo or slider. A
  value the chip state does not explain gets no control, a `:repair` item gets
  an empty combo. A combo offers labels inside the item range, plus the
  current value of a `:keep-current` item when it lies outside the range, an
  int outside it is shown only."
  [table {:keys [chip-key socket-key sid busy? values staged]}
   {:keys [id label kind labels ro repair keep-current] [lo hi] :range}]
  (let [current (get values id)
        wish    (get staged id)
        changed (and (some? wish) (not= wish current))
        shown   (if (some? wish) wish current)
        title   (str label (when changed " *"))
        ev      {:event/type :clone-settings-stage :section chip-key
                 :socket socket-key :sid sid :item id}]
    (cond
      (or ro
          (and (nil? current) (not repair))
          (and (= :int kind) (not (<= lo current hi))))
      (value-row title (items/value-label table id current))

      (= :enum kind)
      (w/c64-narrow-row
       title
       (w/c64-combo (vec (for [[i l] (map-indexed vector labels)
                               :when (or (<= lo i hi)
                                         (and keep-current (= i current)))]
                           {:key i :label l}))
                    shown ev :disabled busy?))

      :else
      (w/c64-narrow-row title (w/c64-slider lo hi shown ev :disabled busy?)))))

(defn- action-row
  "Return READ, plus APPLY LIVE and REVERT when an item is writable, plus
  DEFAULTS when an item has a default."
  [{:keys [items values-fn read-hover apply-hover defaults-hover]}
   {:keys [chip-key socket-key entry busy? hover-popup]}]
  (let [changes (items/pending items values-fn (:staged entry) (get-in entry [:values :raw]))
        ev      (fn [t] {:event/type t :section chip-key :socket socket-key})
        button  (fn [k text label event off? style]
                  (w/c64-hover-button hover-popup [:clone chip-key k] text label event
                                      {:disabled (boolean off?) :style-class style}))]
    {:fx/type     :h-box
     :style-class "c64-hbox"
     :spacing     6
     :children
     (cond-> [(button :read read-hover "READ" (ev :clone-settings-read) busy? "c64-button")]
       (some (complement :ro) items)
       (conj (button :write apply-hover "APPLY LIVE" (ev :clone-settings-apply)
                     (or busy? (empty? changes)) "c64-button-primary")
             (button :revert "Drop the changes that are not applied." "REVERT"
                     (ev :clone-settings-revert)
                     (or busy? (empty? (:staged entry))) "c64-button"))
       (some (comp some? :default) items)
       (conj (button :defaults defaults-hover "DEFAULTS" (ev :clone-settings-defaults)
                     (or busy? (empty? (get-in entry [:values :raw]))) "c64-button")))}))

(defn settings-view
  "Return a settings node of a clone shell for `ctx`, a map of the
  `:settings-view` slot. `layout` holds `:items`, `:values-fn` (register
  image to value map), `:intro`, `:read-hover`, `:apply-hover`,
  `:defaults-hover` (with item defaults only) and `:sid-title` (fn of the
  SID number)."
  [{:keys [items values-fn intro sid-title] :as layout}
   {:keys [chip-key socket-key entry busy?] :as ctx}]
  (let [raws (get-in entry [:values :raw])]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :children
     (into
      [(w/c64-desc intro)
       (action-row layout ctx)]
      (if (empty? raws)
        [(w/c64-label "Press READ to load the chip settings." {:dim true})]
        (for [sid (sort (keys raws))
              :let [row-ctx {:chip-key   chip-key
                             :socket-key socket-key
                             :sid        sid
                             :busy?      busy?
                             :values     (values-fn (get raws sid))
                             :staged     (get-in entry [:staged sid])}]]
          {:fx/type     :v-box
           :style-class "c64-vbox"
           :spacing     6
           :children
           (into [(w/c64-header (sid-title sid))]
                 (map #(item-row items row-ctx %))
                 items)})))}))
