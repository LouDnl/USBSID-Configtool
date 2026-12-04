;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; midi_patches.clj (Configtool)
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


(ns usbsid.ui.sections.midi-patches
  "PATCHES tab of the MIDI section. Pure helpers, state reducers for the
  :midi-ui map and view fns for SID patches, FM OPL patches and arp tables."
  (:require
   [clojure.string :as string]
   [usbsid.midi.patch :as pt]
   [usbsid.ui.sections.midi-ccmap :as cc]
   [usbsid.ui.widgets :as w]))


;;; Kinds, slots, channels

(def kind-items
  "Kind selector choices."
  [{:key :sid   :label "SID PATCH"}
   {:key :fmopl :label "FM OPL"}
   {:key :arp   :label "ARP TABLE"}])

(def kind-names
  "Lower case kind names for messages."
  {:sid "SID patch" :fmopl "FM OPL patch" :arp "arp table"})

(defn label->kind
  "Kind keyword for a selector label, nil when unknown."
  [label]
  (some (fn [{:keys [key] :as i}] (when (= label (:label i)) key)) kind-items))

(defn parse-index
  "Parse the label of a slot or channel combo to a long, nil when not a
  number."
  [label]
  (when (and (string? label) (re-matches #"\d{1,3}" label))
    (Long/parseLong label)))

(defn kind-of
  "Selected kind of the :midi-ui map, :sid by default."
  [m]
  (or (:patch-kind m) :sid))

(defn slot-of
  "Selected slot of the :midi-ui map, 0 by default."
  [m]
  (or (:patch-slot m) 0))

(defn channel-of
  "Selected capture channel (0-15) of the :midi-ui map, 0 by default."
  [m]
  (or (:patch-channel m) 0))

(defn slot-items
  "Slot combo items of a kind."
  [kind]
  (mapv (fn [i] {:key i :label (str i)}) (range (:count (pt/kinds kind)))))

(def channel-items
  "Capture channel combo items, shown as 1-16, keyed 0-15."
  (mapv (fn [i] {:key i :label (str (inc i))}) (range pt/channel-count)))

(defn capture?
  "True when the kind supports CAPTURE."
  [kind]
  (some? (:save (pt/kinds kind))))


;;; Form fields

(defn- field-label [k]
  (string/upper-case (string/replace (name k) "-" " ")))

(defn- hint-of [mn mx] (str mn "-" mx))

(defn field-defs
  "Form fields of a kind as [{:key :label :min :max :hint}] in wire order.
  An arp table has 16 :offset-N fields, :loop-start and :step-count."
  [kind]
  (case kind
    :arp (-> (mapv (fn [i] {:key (keyword (str "offset-" i)) :label (str "STEP " (inc i))
                            :min -128 :max 127 :hint "-128-127"})
                   (range pt/arp-steps))
             (conj {:key :loop-start :label "LOOP START" :min 0 :max 15 :hint "0-15, below step count"}
                   {:key :step-count :label "STEP COUNT" :min 0 :max pt/arp-steps :hint "0-16"}))
    (mapv (fn [{:keys [key min max]}]
            {:key key :label (field-label key) :min min :max max :hint (hint-of min max)})
          (if (= :sid kind) pt/sid-fields pt/fmopl-fields))))

(defn default-data
  "Patch data of a kind with every field at 0."
  [kind]
  (if (= :arp kind)
    {:offsets (vec (repeat pt/arp-steps 0)) :loop-start 0 :step-count 0}
    (into (array-map) (map (fn [{:keys [key]}] [key 0])) (field-defs kind))))

(defn data->texts
  "Map field key to text for patch data of a kind."
  [kind data]
  (if (= :arp kind)
    (into {:loop-start  (str (:loop-start data))
           :step-count  (str (:step-count data))}
          (map-indexed (fn [i v] [(keyword (str "offset-" i)) (str v)]))
          (:offsets data))
    (into {} (map (fn [{:keys [key]}] [key (str (get data key))])) (field-defs kind))))

(defn form-texts
  "Field texts shown in a form: edits over the texts of a data
  (all zero when there is no data)."
  [kind data edits]
  (merge (data->texts kind (or data (default-data kind))) edits))

(defn parse-int-text
  "Parse decimal, $hex or 0xhex text to a long. Return nil when the text is
  not a number."
  [text]
  (let [t (string/trim (or text ""))]
    (cond
      (re-matches #"-?\d{1,9}" t)          (Long/parseLong t)
      (re-matches #"\$[0-9a-fA-F]{1,8}" t) (Long/parseLong (subs t 1) 16)
      (re-matches #"0[xX][0-9a-fA-F]{1,8}" t) (Long/parseLong (subs t 2) 16)
      :else nil)))

(defn- build-data [kind vals]
  (if (= :arp kind)
    {:offsets    (mapv #(get vals (keyword (str "offset-" %))) (range pt/arp-steps))
     :loop-start (:loop-start vals)
     :step-count (:step-count vals)}
    (into (array-map) (map (fn [{:keys [key]}] [key (get vals key)])) (field-defs kind))))

(defn parse-form
  "Validate the field texts of a kind. Return {:data d} or {:errors
  {field-key reason}}. Reasons: :bad-number, :out-of-range,
  :loop-not-below-steps. A fault outside a field is keyed :form."
  [kind texts]
  (let [defs   (field-defs kind)
        parsed (map (fn [{:keys [key min max]}]
                      (let [n (parse-int-text (get texts key))]
                        (cond
                          (nil? n)          [key nil :bad-number]
                          (<= min n max)    [key n nil]
                          :else             [key nil :out-of-range])))
                    defs)
        errors (into {} (keep (fn [[k _ e]] (when e [k e]))) parsed)]
    (if (seq errors)
      {:errors errors}
      (let [data (build-data kind (into {} (map (fn [[k v _]] [k v])) parsed))
            err  (pt/validate-data kind data)]
        (if err
          {:errors {(if (= :loop-start (:field err)) :loop-start :form)
                    (if (= :loop-start (:field err)) :loop-not-below-steps (:reason err))}}
          {:data data})))))

(defn form-result
  "Validate a form of the :midi-ui map for its kind: {:data d} or
  {:errors m}."
  [m]
  (let [kind (kind-of m)]
    (parse-form kind (form-texts kind (:patch-data m) (:patch-edits m)))))

(defn error-text
  "Text for a field error reason of a field def."
  [{:keys [min max]} reason]
  (case reason
    :bad-number           "must be a number (decimal, $hex or 0xhex)"
    :out-of-range         (str "must be " min " to " max)
    :loop-not-below-steps "must be below the step count"
    (name reason)))


;;; Result texts

(defn error-message
  "Text for a failed result map {:error kw ...}."
  [{:keys [error message index field]}]
  (case error
    :no-reply         "no reply from the board"
    :refused-by-board "the board did not keep the data (read-back differs)"
    :not-implemented  "not supported by this backend"
    :no-backend       "no usable MIDI backend: check the port line"
    :exception        (or message "unexpected error")
    :read-failed      (str "no reply for slot " index)
    :bad-index        "slot out of range"
    :bad-channel      "channel out of range"
    :no-capture       "this kind has no capture"
    :io               (or message "file error")
    :bad-json         "file is not valid JSON"
    :not-a-patch      "file is not a usbsid-patch version 1 file"
    :bad-kind         "file holds an unknown patch kind"
    :no-patch-frames  "file holds no patch frames"
    (str (name (or error :unknown)) (when field (str " (" (name field) ")")))))

(defn- slot-name [kind slot] (format "%s slot %d" (kind-names kind) slot))

(defn- fail [what r] (str what " failed: " (error-message r) "."))


;;; State reducers (midi-ui map -> midi-ui map)

(defn with-msg
  "Set the patch status line."
  [m msg]
  (assoc m :patch-msg msg))

(defn with-errors
  "Show field errors and a status line."
  [m errors msg]
  (assoc m :patch-errors errors :patch-msg msg))

(defn with-data
  "Show data in the form and keep it in a bank of its kind at index."
  [m kind index data msg]
  (-> m
      (assoc :patch-data data :patch-edits {} :patch-errors {} :patch-msg msg)
      (assoc-in [:patch-bank kind index] data)))

(defn with-kind
  "Select a kind. Form fields reset, the bank is kept, a slot is clamped."
  [m kind]
  (-> m
      (assoc :patch-kind kind
             :patch-slot (min (slot-of m) (dec (:count (pt/kinds kind))))
             :patch-data nil :patch-edits {} :patch-errors {} :patch-msg nil)))

(defn with-slot
  "Select a slot. A slot held in the bank fills a form when that form
  has no edits."
  [m slot]
  (let [kind  (kind-of m)
        saved (get-in m [:patch-bank kind slot])
        m     (assoc m :patch-slot slot)]
    (if (and saved (empty? (:patch-edits m)))
      (assoc m :patch-data saved :patch-errors {} :patch-msg nil)
      m)))

(defn with-edit
  "Store the text of a field and clear its error."
  [m k text]
  (-> m
      (assoc-in [:patch-edits k] text)
      (update :patch-errors dissoc k)))

(defn read-done
  "Apply the result of a slot read."
  [m kind index r]
  (if (:data r)
    (with-data m kind index (:data r) (str (slot-name kind index) " read."))
    (with-msg m (fail "READ SLOT" r))))

(defn read-all-done
  "Apply the result of a read of every slot of a kind."
  [m kind r]
  (if-let [es (:entries r)]
    (let [m (update-in m [:patch-bank kind] merge es)
          cur (get es (slot-of m))]
      (cond-> (with-msg m (format "Read %d slots of %s." (count es) (kind-names kind)))
        cur (assoc :patch-data cur :patch-edits {} :patch-errors {})))
    (with-msg m (fail "READ ALL" r))))

(defn write-done
  "Apply a result of a slot write (RAM only, read back by the backend)."
  [m kind index r]
  (if (:ok r)
    (with-data m kind index (:data r)
      (str (slot-name kind index) " written to RAM and verified. SAVE STATE keeps it in flash."))
    (with-msg m (fail "WRITE SLOT" r))))

(defn capture-done
  "Apply the result of a capture."
  [m kind channel index r]
  (if (:ok r)
    (with-data m kind index (:data r)
      (format "Channel %d captured into %s (RAM)." (inc channel) (slot-name kind index)))
    (with-msg m (fail "CAPTURE" r))))

(defn file-loaded
  "Show a patch loaded from a JSON file {:kind :data :name} or its error."
  [m fname r]
  (if (:data r)
    (-> m
        (assoc :patch-kind (:kind r) :patch-data (:data r)
               :patch-edits {} :patch-errors {}
               :patch-slot (min (slot-of m) (dec (:count (pt/kinds (:kind r)))))
               :patch-msg (format "Loaded %s from %s. Not sent to the board." (kind-names (:kind r)) fname)))
    (with-msg m (fail "LOAD FILE" r))))

(defn import-summary
  "Text for a parsed .syx {:items :skipped}."
  [fname {:keys [items skipped]}]
  (let [by (frequencies (map :kind items))]
    (format "%s: %d patches (%s), %d frames skipped."
            fname (count items)
            (string/join ", " (map (fn [[k n]] (str n " " (name k))) (sort-by key by)))
            (or skipped 0))))

(defn syx-imported
  "Apply a parsed .syx: fill the bank, show a first item, keep all items
  for WRITE IMPORTED."
  [m fname r]
  (if-let [items (:items r)]
    (let [{:keys [kind index data]} (first items)
          m (reduce (fn [acc i] (assoc-in acc [:patch-bank (:kind i) (:index i)] (:data i)))
                    m items)]
      (-> m
          (assoc :patch-kind kind :patch-slot index :patch-data data
                 :patch-edits {} :patch-errors {}
                 :patch-import {:file fname :items (vec items) :summary (import-summary fname r)}
                 :patch-msg (str "Imported " (import-summary fname r) " Not sent to the board."))))
    (with-msg m (fail "IMPORT SYX" r))))

(defn imported-done
  "Apply the result of WRITE IMPORTED."
  [m r]
  (if (:ok r)
    (with-msg m (format "Wrote %d imported patches to RAM." (:ok r)))
    (with-msg m (str (fail "WRITE IMPORTED" r)
                     (when (:at r) (str " Stopped at " (name (:kind r)) " slot " (:at r) "."))))))

(defn export-items
  "Items [{:kind :index :data}] for EXPORT SYX: the bank of a kind with a
  valid form at a selected slot on top. Return {:items v} or {:errors m}."
  [m]
  (let [kind (kind-of m)
        {:keys [data errors]} (form-result m)]
    (if errors
      {:errors errors}
      {:items (->> (assoc (get-in m [:patch-bank kind] {}) (slot-of m) data)
                   (sort-by key)
                   (mapv (fn [[i d]] {:kind kind :index i :data d})))})))


;;; Descriptions and popups

(def patches-intro
  (str "Read, edit and write SID patches, FM OPL patches and arp tables of the "
       "board, capture a live channel into a slot, and keep patches in files. "
       "Pick the board's MIDI port, choose a kind and a slot, then READ SLOT."))

(def ram-desc
  (str "Writes and captures go to the board RAM only: use STATE > SAVE STATE to "
       "keep them in flash. The board gives no reply to a write, the tool reads "
       "the slot back to check it."))

(def kind-hover
  "KIND:\nSID patch (32 slots), FM OPL patch (32 slots) or arp table (16 slots).")

(def slot-hover
  "SLOT:\nthe board slot that READ SLOT, WRITE SLOT and CAPTURE use.")

(def read-hover
  "READ SLOT:\nread the selected slot from the board into the form below.")

(def read-all-hover
  (str "READ ALL:\nread every slot of this kind from the board. Slots read are "
       "kept for browsing and EXPORT SYX."))

(def write-hover
  (str "WRITE SLOT (RAM):\ncheck the form, send it to the selected slot in board "
       "RAM and read the slot back to verify. Flash is not touched."))

(def channel-hover
  "CHANNEL:\nthe MIDI channel (1-16) whose live state CAPTURE stores.")

(def capture-hover
  (str "CAPTURE:\nstore the live state of the channel into the selected slot "
       "(RAM). A SID capture copies the channel's sound, an FM OPL capture "
       "duplicates the channel's selected instrument."))

(def save-file-hover
  "SAVE FILE:\nwrite the form to a patch file (JSON) on this computer.")

(def load-file-hover
  "LOAD FILE:\nopen a patch file (JSON) into the form. Nothing is sent to the board.")

(def export-hover
  (str "EXPORT SYX:\nwrite the slots read earlier, plus the form at the selected "
       "slot, as a raw SysEx file (.syx)."))

(def import-hover
  (str "IMPORT SYX:\nopen a SysEx file (.syx). The patches fill the form and the "
       "slot list. Nothing is sent until WRITE IMPORTED."))

(def write-imported-hover
  "WRITE IMPORTED:\nsend every patch of the imported file to its slot in board RAM.")

(def kind-descs
  {:sid   "SID PATCH: sound template, filter, two LFOs, arpeggiator and unison settings of one channel."
   :fmopl "FM OPL: two operators with feedback and algorithm, one OPL instrument."
   :arp   "ARP TABLE: 16 semitone offsets (-128 to 127), a loop start and a step count."})


;;; View

(defn- field-row
  [off? errors {:keys [key label hint] :as fdef} text]
  {:fx/type     :h-box
   :style-class "c64-hbox"
   :spacing     6
   :children
   [{:fx/type     :label
     :text        label
     :min-width   150
     :style-class "c64-label"}
    {:fx/type           :text-field
     :style-class       "c64-text-field"
     :pref-column-count 6
     :text              (or text "")
     :disable           off?
     :on-text-changed   {:event/type :patch-edit :field key}}
    (w/c64-label hint {:dim true})
    (w/c64-label (if-let [e (get errors key)] (error-text fdef e) "")
                 {:style-class ["c64-warning-text" "c64-text-wrap"]})]})

(defn- arp-rows
  "Offset rows, then the loop start and step count rows."
  [off? errors defs texts]
  (let [offs (take pt/arp-steps defs)
        tail (drop pt/arp-steps defs)]
    (concat
     (map (fn [d] (field-row off? errors d (get texts (:key d)))) offs)
     (map (fn [d] (field-row off? errors d (get texts (:key d)))) tail))))

(defn patches-children
  "Children of the MIDI section for its PATCHES tab."
  [{:keys [midi-ui config hover-popup]}]
  (let [blocked (cc/blocked-text midi-ui config)
        busy?   (boolean (:busy midi-ui))
        off?    (or (some? blocked) busy?)
        kind    (kind-of midi-ui)
        slot    (slot-of midi-ui)
        imp     (:patch-import midi-ui)
        errors  (:patch-errors midi-ui)
        defs    (field-defs kind)
        texts   (form-texts kind (:patch-data midi-ui) (:patch-edits midi-ui))
        hb      (fn [k text label ev opts]
                  (w/c64-hover-button hover-popup [:patches k] text label ev opts))
        hv      (fn [k text node] (w/c64-hover hover-popup [:patches k] text node))]
    (cond->
     [(w/c64-desc patches-intro)
      (cc/port-header midi-ui hover-popup)]
      blocked
      (conj (w/c64-label blocked {:style-class ["c64-warning-text" "c64-text-wrap"]}))
      (:status-msg midi-ui)
      (conj (w/c64-label (:status-msg midi-ui) {:style-class ["c64-label" "c64-text-wrap"]}))
      (:patch-msg midi-ui)
      (conj (w/c64-label (:patch-msg midi-ui) {:style-class ["c64-label" "c64-text-wrap"]}))
      :always
      (into
       [(w/c64-separator)
        (w/c64-header "PATCH LIBRARY")
        (w/c64-desc ram-desc)
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(w/c64-label "Kind")
          (hv :kind kind-hover
              (w/c64-combo kind-items kind {:event/type :patch-kind-selected} :disabled busy?))
          (w/c64-label "Slot")
          (hv :slot slot-hover
              (w/c64-combo (slot-items kind) slot {:event/type :patch-slot-selected}
                           :disabled busy?))]}
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(hb :read read-hover "READ SLOT" {:event/type :patch-read} {:disabled off?})
          (hb :read-all read-all-hover "READ ALL" {:event/type :patch-read-all} {:disabled off?})
          (hb :write write-hover "WRITE SLOT (RAM)" {:event/type :patch-write}
              {:disabled off? :style-class "c64-button-danger"})]}])
      (capture? kind)
      (into
       [(w/c64-desc "CAPTURE stores what a MIDI channel plays live into the selected slot.")
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(w/c64-label "Channel")
          (hv :channel channel-hover
              (w/c64-combo channel-items (channel-of midi-ui)
                           {:event/type :patch-channel-selected} :disabled busy?))
          (hb :capture capture-hover "CAPTURE" {:event/type :patch-capture} {:disabled off?})]}])
      :always
      (into
       [(w/c64-desc "Files hold patches on this computer. LOAD and IMPORT only fill the form.")
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(hb :save-file save-file-hover "SAVE FILE" {:event/type :patch-save-file} {:disabled busy?})
          (hb :load-file load-file-hover "LOAD FILE" {:event/type :patch-load-file} {:disabled busy?})
          (hb :export export-hover "EXPORT SYX" {:event/type :patch-export-syx} {:disabled busy?})
          (hb :import import-hover "IMPORT SYX" {:event/type :patch-import-syx} {:disabled busy?})]}])
      imp
      (into
       [(w/c64-label (:summary imp) {:style-class ["c64-label" "c64-text-wrap"]})
        (hb :write-imported write-imported-hover "WRITE IMPORTED" {:event/type :patch-write-imported}
            {:disabled off? :style-class "c64-button-danger"})])
      :always
      (into
       (concat
        [(w/c64-separator)
         (w/c64-header (format "%s, SLOT %d" (string/upper-case (kind-names kind)) slot))
         (w/c64-desc (get kind-descs kind))
         (w/c64-desc "Fields start at 0 until a slot is read or a file is loaded. Values are decimal, $hex or 0xhex.")]
        (when-let [e (:form errors)]
          [(w/c64-label (str "Form: " (error-message {:error e})) {:style-class ["c64-warning-text" "c64-text-wrap"]})])
        (if (= :arp kind)
          (arp-rows busy? errors defs texts)
          (map (fn [d] (field-row busy? errors d (get texts (:key d)))) defs)))))))
