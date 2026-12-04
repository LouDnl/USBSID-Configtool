;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; fpgasid.clj (Configtool)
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

(ns usbsid.ui.sections.fpgasid
  "F51D"
  (:require
   #_{:clj-kondo/ignore [:unused-namespace]}
   [usbsid.events :as events] ; REPL block at the end
   [usbsid.sid.fpgasid]       ; REPL block at the end
   [usbsid.sid.fpgasid-plan :as plan]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.widgets :as w]))


;;; Texts

(def read-hover
  "Read diagnostics, the stored slots A and B and the live settings.")

(def apply-hover
  (str "Write the changed settings to the chip and read them back. "
       "Live only, nothing is written to the chip flash."))

(def revert-hover
  "Drop the changes that are not applied.")

(def ^:private intro-text
  (str "Live settings revert at power-off, nothing is written to the chip "
       "flash. Set the SID type with the SID type row above. Changed settings "
       "carry a *."))


;;; Read only values

(defn- value-row
  [label text]
  (w/c64-narrow-row label (w/c64-label text {:style-class ["c64-label-dim" "c64-text-wrap"]})))

(defn- binary-byte [v]
  (let [s (Integer/toBinaryString v)]
    (str (subs "00000000" (min 8 (count s))) s)))

(defn- diag-view
  [{:keys [cpld fpga-rev pca select-pins unique-id clock-us]}]
  [(w/c64-header "DIAGNOSTICS")
   (value-row "Identifier" "$F51D (FPGASID)")
   (value-row "CPLD revision" (format "$%02X" cpld))
   (value-row "FPGA revision" (format "$%02X" fpga-rev))
   (value-row "PCA revision" (format "$%02X" pca))
   (value-row "Unique ID" unique-id)
   (value-row "Clock period" (format "%.3f us" clock-us))
   (value-row "Select pins" (format "$%02X 0b%s" select-pins (binary-byte select-pins)))])

(defn- stored-sid-text
  "Return the stored bytes of one SID as hex plus one line per setting."
  [sid {:keys [raw values]}]
  (apply str
         (apply format "SID %d: %02X %02X %02X" sid raw)
         (for [{:keys [id label]} (plan/sid-items sid)
               :when (and (contains? values id) (not= :quick-type id))]
           (format "\n  %s: %s" label (plan/value-label id (get values id))))))

(defn- stored-view
  [{:keys [stored index bias]}]
  (into [(w/c64-header "STORED SLOTS")
         (w/c64-desc (str "Read only. A jumper on the chip selects the slot "
                          "loaded at power-up."))]
        (for [[slot slot-name] [[:a "A"] [:b "B"]]]
          {:fx/type     :v-box
           :style-class "c64-vbox"
           :spacing     4
           :children
           (into [(w/c64-label (format "Slot %s: index $%02X, filter bias byte $%02X"
                                       slot-name (get index slot) (get bias slot))
                              {:style-class ["c64-label" "c64-text-wrap"]})]
                 (for [sid [1 2]]
                   (w/c64-label (stored-sid-text sid (get-in stored [slot sid]))
                                {:style-class ["c64-label-dim" "c64-text-wrap"]})))})))


;;; Live settings

(defn- item-row
  "Return the row of one setting of SID `sid`: a label, combo or slider."
  [{:keys [socket-key sid busy? read-values staged written]}
   {:keys [id label kind labels ro write-only] [lo hi] :range}]
  (let [current (get read-values id)
        wish    (get staged id)
        changed (and (some? wish) (not= wish current))
        shown   (if (some? wish) wish current)
        title   (str label (when changed " *"))
        ev      {:event/type :fpgasid-stage :socket socket-key :sid sid :item id}]
    (cond
      ro
      (value-row title (plan/value-label id current))

      (= :enum kind)
      (w/c64-narrow-row
       title
       (w/c64-combo (vec (map-indexed (fn [i l] {:key i :label l}) labels))
                    shown ev :disabled busy?))

      :else
      (w/c64-narrow-row
       title
       {:fx/type     :h-box
        :style-class "c64-hbox"
        :spacing     6
        :children
        (cond->
         [(w/c64-slider lo hi (or shown (get written id) 0) ev
                        :disabled busy? :show-value (not (and write-only (nil? wish))))]
          write-only
          (conj (w/c64-label (cond
                               (some? wish)           "write only"
                               (some? (get written id)) (format "last written %d" (get written id))
                               :else                  "write only, value unknown")
                             {:dim true})))}))))

(defn- sid-view
  [{:keys [socket-key entry busy?]} sid]
  (let [raw     (get-in entry [:values :raw sid])
        digifix (get-in entry [:values :digifix sid])
        row-ctx {:socket-key  socket-key
                 :sid         sid
                 :busy?       busy?
                 :read-values (plan/decode-raw sid raw)
                 :staged      (get-in entry [:staged sid])
                 :written     (if digifix {:digifix digifix} {})}]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     6
     :children
     (into [(w/c64-header (format "SID %d LIVE SETTINGS" sid))]
           (for [it (plan/sid-items sid)
                 :when (not= :quick-type (:id it))]
             (item-row row-ctx it)))}))

(defn- action-row
  [{:keys [socket-key entry busy? hover-popup]}]
  (let [raws    (get-in entry [:values :raw])
        changes (plan/pending (:staged entry) raws)
        ev      (fn [t] {:event/type t :socket socket-key :section :fpgasid})
        button  (fn [k text label event off? style]
                  (w/c64-hover-button hover-popup [:clone :fpgasid k] text label event
                                      {:disabled (boolean off?) :style-class style}))]
    {:fx/type     :h-box
     :style-class "c64-hbox"
     :spacing     6
     :children
     [(button :read read-hover "READ" (ev :fpgasid-read) busy? "c64-button")
      (button :write apply-hover "APPLY LIVE" (ev :fpgasid-apply)
              (or busy? (empty? changes)) "c64-button-primary")
      (button :revert revert-hover "REVERT" (ev :fpgasid-revert)
              (or busy? (empty? (:staged entry))) "c64-button")]}))

(defn settings-view
  "Return a settings node of the clone shell. `ctx` is the map of
  `clone-section`'s `:settings-view`. Read state data only, no device I/O."
  [{:keys [entry] :as ctx}]
  (let [{:keys [diag raw]} (:values entry)]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :children
     (vec
      (concat
       [(w/c64-desc intro-text)
        (action-row ctx)]
       (if-not diag
         [(w/c64-label "Press READ to load the chip settings." {:dim true})]
         (concat
          (for [sid (sort (keys raw))]
            (sid-view ctx sid))
          (when (< (:fpga-rev diag) plan/min-sid2-rev)
            [(w/c64-label (format "SID 2 settings need FPGA revision %d or higher."
                                  plan/min-sid2-rev)
                          {:style-class ["c64-label-dim" "c64-text-wrap"]})])
          [(w/c64-separator)]
          (diag-view diag)
          [(w/c64-separator)]
          (stored-view diag)))))}))


;;; F51D

(defn fpgasid-section
  "I hold the one true specials!"
  [{:keys [config connection hover-popup clone-ui]}]
  (s-clone/clone-section
   {:chip-key      :fpgasid
    :config        config
    :connection    connection
    :clone-ui      clone-ui
    :hover-popup   hover-popup
    :settings-view settings-view}))

(comment "Fake chip for fpgasid"

         (usbsid.sid.fpgasid/clear-config)
         (usbsid.state/set-chiptype! :chiptwo :fpgasid)
         (events/handle {:event/type :refresh})
         @active_socket
         (swap! usbsid.state/*state assoc-in
                [:connection (condp = v "One" :chipone "Two" :chiptwo)]
                :fpgasid)

         (tap> usbsid.state/*state)

         (tap> (usbsid.sid.fpgasid/read-config false 0x00)) ; Force read test-buffer config
         )
