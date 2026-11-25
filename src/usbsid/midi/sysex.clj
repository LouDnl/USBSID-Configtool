;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; sysex.clj (Configtool)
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

(ns usbsid.midi.sysex
  "Pure codec for the USBSID-Pico CC map SysEx frames. Frames are vectors
  of ints 0-255. No MIDI I/O and no file I/O.")


;;; Constants

(def manufacturer-id 0x50)
(def cmd-ccmap-set   0x2C)
(def cmd-ccmap-dump  0x2D)
(def cmd-ccmap-data  0x2E)
(def cmd-ccmap-reset 0x2F)

(def ids-per-page 24)
(def page-count 4)
(def data-frame-size 53)
(def fn-count "Function ids covered by the map." 64)
(def remap-count "Ids 0-51 accept a new CC number." 52)
(def unassigned "Wire byte for an unassigned id." 0xFF)
(def cc-max 116)

(def reset-defaults 0)
(def reset-clear 1)

(def id-names
  "Short name per function id, index = id."
  (vec (re-seq #"\S+"
               (str "NOTE PWM NOIS PULS SAWT TRIA TEST RMOD SYNC GATE ATT DEC SUS REL FFC RES "
                    "FLT1 FLT2 FLT3 FLTE 3OFF HPF BPF LPF VOL SID1 SID2 SID3 SID4 VCE1 VCE2 VCE3 "
                    "GTEN SPLY VELM LFOW LFOR LFOD LFOT PORT ARPM ARPR ARPO ARPE ARPT LFO2W LFO2R "
                    "LFO2D LFO2T UNIS UDET FMEN CEN CDI CRE BMSB BLSB MOD MODL ASOF RACT ANOF MONO POLY"))))

(def ^:private id-by-name (zipmap id-names (range)))


;;; Helpers

(defn- byte-int? [x] (and (integer? x) (<= 0 x 255)))

(defn- nibbles [v] [(bit-and (bit-shift-right v 4) 0x0F) (bit-and v 0x0F)])

(defn- join-nibbles [hi lo] (bit-or (bit-shift-left hi 4) lo))

(defn legal-cc?
  "True for a CC number a remappable id may take: 0-116."
  [n]
  (and (integer? n) (<= 0 n cc-max)))

(defn validate-set
  "Return nil for a legal SET or a keyword naming the refusal:
  :bad-id (not 0-63), :fixed-id (52-63), :reserved-number (117-119),
  :bad-number, :duplicate. A nil number unassigns the id. The three-argument
  form also checks the number against the other ids of the current map
  (vector or map, id -> number or nil)."
  ([id number]
   (cond
     (not (and (integer? id) (<= 0 id (dec fn-count)))) :bad-id
     (>= id remap-count)                                :fixed-id
     (nil? number)                                      nil
     (not (integer? number))                            :bad-number
     (<= 117 number 119)                                :reserved-number
     (not (legal-cc? number))                           :bad-number
     :else                                              nil))
  ([current id number]
   (or (validate-set id number)
       (when (and (some? number)
                  (some (fn [[i n]] (and (not= i id) (= n number)))
                        (if (map? current) current (map-indexed vector current))))
         :duplicate))))


;;; Frame builders

(defn ccmap-set-frame
  "Build the 7 byte SET frame. A nil number unassigns the id. Throw
  ex-info with :reason when validate-set refuses the pair."
  [id number]
  (when-let [reason (validate-set id number)]
    (throw (ex-info (str "Illegal CC map SET: " (name reason))
                    {:reason reason :id id :number number})))
  (into [0xF0 manufacturer-id cmd-ccmap-set id]
        (conj (nibbles (if (nil? number) unassigned number)) 0xF7)))

(defn ccmap-dump-frame
  "Build the DUMP request frame for page 0-3."
  [page]
  (when-not (and (integer? page) (< -1 page page-count))
    (throw (ex-info "CC map page out of range" {:page page})))
  [0xF0 manufacturer-id cmd-ccmap-dump page 0xF7])

(defn ccmap-reset-frame
  "Build the RESET frame. Mode 0 restores the compiled defaults, mode 1
  unassigns every remappable id."
  [mode]
  (when-not (#{reset-defaults reset-clear} mode)
    (throw (ex-info "CC map reset mode must be 0 or 1" {:mode mode})))
  [0xF0 manufacturer-id cmd-ccmap-reset mode 0xF7])

(defn ccmap-data-frame
  "Build a DATA frame for a page from a vector of 24 entries (number or
  nil). Mirrors the device encoding, for tests and simulators."
  [page entries]
  (when-not (and (integer? page) (< -1 page page-count) (= ids-per-page (count entries)))
    (throw (ex-info "Bad CC map DATA page" {:page page :count (count entries)})))
  (-> [0xF0 manufacturer-id cmd-ccmap-data page]
      (into (mapcat (fn [n] (nibbles (if (nil? n) unassigned n)))) entries)
      (conj 0xF7)))


;;; DATA parsing

(defn data-frame-error
  "Return nil for a well formed DATA frame, else a keyword: :bad-length,
  :bad-header, :bad-page, :bad-nibble or :bad-terminator."
  [frame]
  (let [b (vec frame)]
    (cond
      (not= data-frame-size (count b))                       :bad-length
      (not (every? byte-int? b))                             :bad-header
      (not= [0xF0 manufacturer-id cmd-ccmap-data] (subvec b 0 3)) :bad-header
      (not (< -1 (nth b 3) page-count))                      :bad-page
      (not= 0xF7 (peek b))                                   :bad-terminator
      (not (every? #(<= % 0x0F) (subvec b 4 (dec data-frame-size)))) :bad-nibble
      :else nil)))

(defn parse-ccmap-data
  "Decode a DATA frame to {:page n :entries {id number-or-nil}} with 24
  ids. Return nil when data-frame-error finds a fault."
  [frame]
  (when-not (data-frame-error frame)
    (let [b    (vec frame)
          page (nth b 3)]
      {:page    page
       :entries (into (sorted-map)
                      (for [i (range ids-per-page)
                            :let [v (join-nibbles (nth b (+ 4 (* 2 i))) (nth b (+ 5 (* 2 i))))]]
                        [(+ (* page ids-per-page) i) (when (not= v unassigned) v)]))})))

(defn assemble-ccmap
  "Join parsed pages 0-3 into a vector of 64 entries (number or nil),
  index = id. Return nil unless each page 0-3 is present once. Ids above
  63 are dropped."
  [pages]
  (when (= (set (range page-count)) (set (map :page pages)))
    (when (= page-count (count pages))
      (let [all (into {} (map :entries) pages)]
        (mapv all (range fn-count))))))


;;; Presets (usbsid-ccmap, version 1)

(def preset-format "usbsid-ccmap")
(def preset-version 1)

(defn ccmap->preset
  "Build the preset map for a 64 entry CC map (vector, number or nil).
  Only ids 0-51 are stored, keyed by short name."
  [ccmap]
  {"format"  preset-format
   "version" preset-version
   "map"     (into (sorted-map)
                   (map (fn [id] [(nth id-names id) (nth ccmap id)]))
                   (range remap-count))})

(defn preset->ccmap
  "Validate a preset map and return {:plan {id number}} with the assigned
  ids only, or {:error kw :name s} for the first fault. Errors:
  :not-a-preset, :unknown-name, :illegal-number, :duplicate."
  [preset]
  (let [m (get preset "map")]
    (if-not (and (map? preset) (= preset-format (get preset "format")) (map? m)
                 (= preset-version (get preset "version")))
      {:error :not-a-preset}
      (loop [[[nm num] & more :as entries] (sort-by key m)
             plan {}]
        (cond
          (empty? entries) {:plan plan}
          (not (and (string? nm) (some-> (id-by-name nm) (< remap-count))))
          {:error :unknown-name :name nm}
          (nil? num) (recur more plan)
          (not (and (integer? num) (legal-cc? num)))
          {:error :illegal-number :name nm}
          (contains? (set (vals plan)) num) {:error :duplicate :name nm}
          :else (recur more (assoc plan (id-by-name nm) num)))))))
