;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; patch.clj (Configtool)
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


(ns usbsid.midi.patch
  "Pure codec for the USBSID-Pico patch SysEx frames: SID patches, FM OPL
  instruments and arp tables. Three kinds (:sid :fmopl :arp) share one
  frame shape F0 50 <cmd> <index> <nibbles> F7. Frames are vectors of ints
  0-255. No MIDI I/O and no file I/O."
  (:require
   [clojure.string :as string]
   [usbsid.midi.sysex :as sx]))


;;; Kinds

(def kinds
  "Frame facts per kind. :load, :dump, :data and :save are command ids
  (:save is the capture command, nil when absent), :nibbles the payload
  size, :count the slot count."
  {:sid   {:load 0x20 :dump 0x21 :data 0x22 :save 0x2A :nibbles 48 :count 32}
   :fmopl {:load 0x23 :dump 0x24 :data 0x25 :save 0x2B :nibbles 22 :count 32}
   :arp   {:load 0x27 :dump 0x28 :data 0x29 :save nil  :nibbles 36 :count 16}})

(def channel-count "Channels a capture frame may name (0-15)." 16)

(defn- kind-info [kind]
  (or (kinds kind)
      (throw (ex-info "Unknown patch kind" {:reason :bad-kind :kind kind}))))

(defn frame-size
  "Return the byte count of a LOAD or DATA frame of a kind."
  [kind]
  (+ 5 (:nibbles (kind-info kind))))


;;; Field tables

(defn- fld
  ([k size] (fld k size 0 (if (= size 2) 0xFFFF 0xFF)))
  ([k size lo hi] {:key k :size size :min lo :max hi}))

(def sid-fields
  "SID patch fields in wire order. :size 1 is one byte (two nibbles), 2 is
  a u16 (four nibbles). Ranges follow the firmware struct comments."
  [(fld :tmpl-contr 1) (fld :tmpl-attdec 1) (fld :tmpl-susrel 1)
   (fld :tmpl-pwmlo 1) (fld :tmpl-pwmhi 1)
   (fld :filter-cutoff 2 0 2047)
   (fld :resonance 1 0 15) (fld :filter-routing 1 0 15) (fld :filter-mode 1 0 0x70)
   (fld :lfo-wave 1 0 3) (fld :lfo-rate 1) (fld :lfo-depth 1) (fld :lfo-dest 1 0 2)
   (fld :arp-mode 1 0 5) (fld :arp-rate 1) (fld :arp-octaves 1 0 3)
   (fld :bend-range 1)
   (fld :lfo2-wave 1 0 3) (fld :lfo2-rate 1) (fld :lfo2-depth 1) (fld :lfo2-dest 1 0 2)
   (fld :unison-enabled 1 0 1) (fld :unison-detune 1)])

(def fmopl-fields
  "FM OPL fields in wire order, all one byte."
  (mapv #(fld % 1)
        [:op-mult-0 :op-mult-1 :op-ksl-tl-0 :op-ksl-tl-1 :op-ar-dr-0 :op-ar-dr-1
         :op-sl-rr-0 :op-sl-rr-1 :op-wave-0 :op-wave-1 :feedback-algo]))

(def arp-steps "Offsets per arp table." 16)

(defn field-json-name
  "Return the JSON key of a field keyword: :tmpl-contr gives tmpl_contr."
  [k]
  (string/replace (name k) "-" "_"))

(defn- fields-of [kind]
  (case kind :sid sid-fields :fmopl fmopl-fields))


;;; Nibble helpers

(defn- nibbles-of [v size]
  (case (long size)
    1 [(bit-and (bit-shift-right v 4) 0xF) (bit-and v 0xF)]
    2 [(bit-and (bit-shift-right v 12) 0xF) (bit-and (bit-shift-right v 8) 0xF)
       (bit-and (bit-shift-right v 4) 0xF) (bit-and v 0xF)]))

(defn- join-nibs [ns]
  (reduce (fn [acc n] (bit-or (bit-shift-left acc 4) n)) 0 ns))

(defn- byte-int? [x] (and (integer? x) (<= 0 x 255)))


;;; Validation

(defn validate-patch
  "Return nil for a legal SID or FM OPL patch map, else
  {:reason kw :field k}. Reasons: :missing-field, :bad-value (not an
  integer), :out-of-range, :unknown-field."
  [kind patch]
  (let [fs (fields-of kind)
        known (set (map :key fs))]
    (or (some (fn [{:keys [key min max]}]
                (let [v (get patch key)]
                  (cond
                    (nil? v)           {:reason :missing-field :field key}
                    (not (integer? v)) {:reason :bad-value :field key}
                    (not (<= min v max)) {:reason :out-of-range :field key})))
              fs)
        (some (fn [k] (when-not (known k) {:reason :unknown-field :field k}))
              (keys patch)))))

(defn validate-arp
  "Return nil for a legal arp table {:offsets [16 ints] :loop-start n
  :step-count n}, else {:reason kw :field k}. Offsets are -128..127,
  step-count 0-16, loop-start below step-count when step-count is above 0."
  [{:keys [offsets loop-start step-count] :as t}]
  (cond
    (not (map? t))                                    {:reason :not-a-table}
    (not (and (sequential? offsets) (= arp-steps (count offsets))))
    {:reason :bad-offsets :field :offsets}
    (not (every? #(and (integer? %) (<= -128 % 127)) offsets))
    {:reason :out-of-range :field :offsets}
    (not (and (integer? step-count) (<= 0 step-count arp-steps)))
    {:reason :out-of-range :field :step-count}
    (not (and (integer? loop-start) (<= 0 loop-start 255)))
    {:reason :out-of-range :field :loop-start}
    (and (pos? step-count) (>= loop-start step-count))
    {:reason :out-of-range :field :loop-start}
    :else nil))

(defn validate-data
  "Validate patch data of any kind. Return nil or {:reason kw :field k}."
  [kind data]
  (case kind
    :arp (validate-arp data)
    (validate-patch kind data)))

(defn validate-index
  "Return nil for a slot index legal for the kind, else :bad-index."
  [kind index]
  (when-not (and (integer? index) (< -1 index (:count (kind-info kind))))
    :bad-index))

(defn validate-channel
  "Return nil for a capture channel 0-15, else :bad-channel."
  [channel]
  (when-not (and (integer? channel) (< -1 channel channel-count))
    :bad-channel))

(defn normalize-arp
  "Apply the firmware clamp of an arp LOAD to a table: step-count to 16,
  loop-start to 0 when it is not below a non-zero step-count."
  [{:keys [offsets loop-start step-count]}]
  (let [sc (min step-count arp-steps)]
    {:offsets (vec offsets)
     :loop-start (if (and (pos? sc) (>= loop-start sc)) 0 loop-start)
     :step-count sc}))


;;; Payload codec

(defn- throw-invalid [what reason m]
  (throw (ex-info (str "Illegal " what ": " (name reason)) (assoc m :reason reason))))

(defn encode-payload
  "Encode patch data of a kind to its nibble vector. Throw ex-info with
  :reason when validate-data refuses the data."
  [kind data]
  (kind-info kind)
  (when-let [{:keys [reason field]} (validate-data kind data)]
    (throw-invalid "patch data" reason {:kind kind :field field}))
  (case kind
    :arp (-> []
             (into (mapcat #(nibbles-of (bit-and % 0xFF) 1)) (:offsets data))
             (into (nibbles-of (:loop-start data) 1))
             (into (nibbles-of (:step-count data) 1)))
    (into [] (mapcat (fn [{:keys [key size]}] (nibbles-of (get data key) size)))
          (fields-of kind))))

(defn decode-payload
  "Decode a nibble vector of the right size to patch data of a kind. No
  range check: the board may hold any byte."
  [kind nibs]
  (let [nibs (vec nibs)]
    (case kind
      :arp (let [byte-at (fn [i] (join-nibs (subvec nibs (* 2 i) (+ 2 (* 2 i)))))
                 sbyte   (fn [b] (if (>= b 128) (- b 256) b))]
             {:offsets    (mapv (comp sbyte byte-at) (range arp-steps))
              :loop-start (byte-at arp-steps)
              :step-count (byte-at (inc arp-steps))})
      (loop [[{:keys [key size]} & more] (fields-of kind) pos 0 out (array-map)]
        (if key
          (recur more (+ pos (* 2 size))
                 (assoc out key (join-nibs (subvec nibs pos (+ pos (* 2 size))))))
          out)))))


;;; Frame builders

(defn patch-dump-frame
  "Build the DUMP request frame for a slot. Throw ex-info on a bad index."
  [kind index]
  (when-let [r (validate-index kind index)] (throw-invalid "DUMP" r {:kind kind :index index}))
  [0xF0 sx/manufacturer-id (:dump (kind-info kind)) index 0xF7])

(defn patch-load-frame
  "Build the LOAD frame writing data into a slot (RAM only)."
  [kind index data]
  (when-let [r (validate-index kind index)] (throw-invalid "LOAD" r {:kind kind :index index}))
  (-> [0xF0 sx/manufacturer-id (:load (kind-info kind)) index]
      (into (encode-payload kind data))
      (conj 0xF7)))

(defn patch-data-frame
  "Build the DATA frame the board answers a DUMP with. For tests, simulators
  and .syx export."
  [kind index data]
  (when-let [r (validate-index kind index)] (throw-invalid "DATA" r {:kind kind :index index}))
  (-> [0xF0 sx/manufacturer-id (:data (kind-info kind)) index]
      (into (encode-payload kind data))
      (conj 0xF7)))

(defn patch-capture-frame
  "Build the capture frame: the board stores the live state of a channel
  (0-15, zero based) into a slot. Kinds :sid and :fmopl only."
  [kind channel index]
  (let [save (:save (kind-info kind))]
    (when-not save (throw-invalid "capture" :no-capture {:kind kind}))
    (when-let [r (validate-channel channel)] (throw-invalid "capture" r {:channel channel}))
    (when-let [r (validate-index kind index)] (throw-invalid "capture" r {:index index}))
    [0xF0 sx/manufacturer-id save channel index 0xF7]))


;;; DATA parsing

(defn data-frame-error
  "Return nil for a well formed DATA (or LOAD) frame of a kind, else a
  keyword: :bad-length, :bad-header, :bad-index, :bad-nibble or
  :bad-terminator. A frame with the LOAD command is accepted too."
  [kind frame]
  (let [{:keys [load data count]} (kind-info kind)
        b (vec frame)
        n (frame-size kind)]
    (cond
      (not= n (clojure.core/count b))                 :bad-length
      (not (every? byte-int? b))                      :bad-header
      (not (and (= [0xF0 sx/manufacturer-id] (subvec b 0 2))
                (#{load data} (nth b 2))))            :bad-header
      (not (< -1 (nth b 3) count))                    :bad-index
      (not= 0xF7 (peek b))                            :bad-terminator
      (not (every? #(<= % 0x0F) (subvec b 4 (dec n)))) :bad-nibble
      :else nil)))

(defn parse-patch-data
  "Decode a DATA frame of a kind to {:index n :data d}. Return nil when
  data-frame-error finds a fault."
  [kind frame]
  (when-not (data-frame-error kind frame)
    (let [b (vec frame)]
      {:index (nth b 3)
       :data  (decode-payload kind (subvec b 4 (dec (count b))))})))

(defn detect-kind
  "Return the kind (:sid :fmopl :arp) whose DATA or LOAD command a frame
  carries and that parses, else nil."
  [frame]
  (let [b (vec frame)]
    (when (and (>= (count b) 3) (= [0xF0 sx/manufacturer-id] (subvec b 0 2)))
      (some (fn [[k {:keys [load data]}]]
              (when (and (#{load data} (nth b 2)) (nil? (data-frame-error k b))) k))
            kinds))))

(defn split-frames
  "Split a byte sequence into the F0 ... F7 frames it holds, as vectors of
  ints. Bytes outside a frame and an unterminated tail are dropped."
  [bs]
  (loop [[x & more :as xs] (map #(bit-and (long %) 0xFF) bs) cur nil out []]
    (cond
      (empty? xs)      out
      (= x 0xF0)       (recur more [x] out)
      (nil? cur)       (recur more nil out)
      (= x 0xF7)       (recur more nil (conj out (conj cur x)))
      :else            (recur more (conj cur x) out))))
