;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; sidemu_plan.clj (Configtool)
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


(ns usbsid.sid.sidemu-plan
  "SIDEmu settings as `usbsid.sid.bus` plans: item table, decode, read and
  write plans. Pure, no driver, no JavaFX.

  Config mode turns `$1e` into an offset select and `$1f` into its data, with
  38 bus cycles after every access. Every plan checks the identity and ends
  with the leave sequence. Writes reach the offsets `$00` (bits 3..7), `$01`
  (bits 0..1) and `$08` only: the model changes through CLONE_SET_SIDTYPE,
  the flash save runs through CLONE_SYNC. Of the custom models only the flags
  are read."
  (:require
   [usbsid.sid.items :as items]))


;;; Item table

(defn- flag [id label off mask shift]
  {:id id :label label :kind :enum :range [0 1] :labels ["Off" "On"]
   :off off :mask mask :shift shift})

(defn- raw [id label off]
  {:id id :label label :kind :hex :off off :mask 0xFF :shift 0 :ro true})

(def items
  "List the settings. `:off` is the config offset, `:mask` and `:shift` give
  the bits of the item, `:wide` marks a 16 bit value in two offsets."
  [{:id :model :label "SID model" :kind :enum :range [0 7]
    :labels ["R2" "R3" "R4" "R4AR" "R5" "Custom 1" "Custom 2" "Custom 3"]
    :off 0x00 :mask 0x07 :shift 0 :ro true}
   (flag :osc1 "Oscillator 1" 0x00 0x08 3)
   (flag :osc2 "Oscillator 2" 0x00 0x10 4)
   (flag :osc3 "Oscillator 3" 0x00 0x20 5)
   (flag :extin "EXT IN" 0x00 0x40 6)
   (flag :filter "Filter" 0x00 0x80 7)
   (flag :leds "LEDs" 0x01 0x01 0)
   (flag :speech "Speech" 0x01 0x02 1)
   {:id :pot-x :label "Pot X smoothing" :kind :int :range [0 15]
    :off 0x08 :mask 0xF0 :shift 4}
   {:id :pot-y :label "Pot Y smoothing" :kind :int :range [0 15]
    :off 0x08 :mask 0x0F :shift 0}
   (raw :test-bits "Test signal bits" 0x02)
   (raw :test-speed "Test signal speed" 0x03)
   (assoc (raw :output-bias "Output bias" 0x04) :wide true)
   (raw :jp1 "Jumper 1 function" 0x06)
   (raw :jp2 "Jumper 2 function" 0x07)])

(def ^:private read-offsets (range 0x00 0x09))

(def ^:private custom-flag-offsets
  "Map each custom model variant to the config offset of its flags."
  {5 0x10, 6 0x20, 7 0x30})

(def ^:private keep-masks
  "Map each writable offset to the bits a write must keep."
  {0x00 0x07, 0x01 0xFC, 0x08 0x00})


;;; Decode

(defn- decode-item [{:keys [off mask shift wide kind]} image]
  (let [b (get image off)]
    (cond
      (nil? b) nil
      wide     (when-let [lo (get image (inc off))]
                 (format "$%04X" (bit-or (bit-shift-left b 8) lo)))
      :else    (let [v (bit-shift-right (bit-and b mask) shift)]
                 (if (= :hex kind) (format "$%02X" v) v)))))

(defn values
  "Return the value map of register image `image` ({offset byte})."
  [image]
  (into {} (keep (fn [it] (when-some [v (decode-item it image)] [(:id it) v])))
        items))


;;; Blocks

(def ^:private wait 38)

(defn- write-steps [off v]
  [[:w off v 6] [:cyc wait]])

(def ^:private open-steps
  (vec (concat (write-steps 0x1E 0x42) (write-steps 0x1E 0x45))))

(def exit-steps
  "Leave config mode."
  (vec (concat (write-steps 0x1E 0x42) (write-steps 0x1E 0x60))))

(def ^:private id-steps
  "Check that identity character 0 reads `S`."
  (vec (concat (write-steps 0x1E 0xFE)
               (write-steps 0x1F 0x00)
               [[:r 0x1F 6] [:expect 0x53] [:cyc wait]])))

(def ^:private enter-steps
  (into open-steps id-steps))

(defn- select-steps [off]
  (write-steps 0x1E off))


;;; Plan guard

(def ^:private select-values
  (into #{0x42 0x45 0x60 0xFE} (concat read-offsets (vals custom-flag-offsets))))

(defn check-plan
  "Return a refusal message when `plan` could leave the SIDEmu whitelist,
  else nil. A data write needs a writable offset selected, an `:expect` of
  its old byte before it, and unchanged protected bits."
  [{:keys [enter body exit]}]
  (if (not= exit-steps (vec exit))
    "refused: the plan has no exit block"
    (loop [[[kind off v :as step] & more] (concat enter body)
           sel nil, read? false, old {}]
      (case kind
        nil     (when step "refused: unknown step")
        :r      (recur more sel (= 0x1F off) old)
        :expect (recur more sel false (cond-> old (and read? sel) (assoc sel off)))
        :w      (cond
                  (and (= 0x1E off) (select-values v))
                  (recur more v false old)

                  (and (= 0x1F off) (= 0xFE sel) (= 0 v))
                  (recur more sel false old)

                  (and (= 0x1F off)
                       (contains? keep-masks sel)
                       (contains? old sel)
                       (zero? (bit-and (keep-masks sel) (bit-xor v (old sel)))))
                  (recur more sel false old)

                  :else
                  (format "refused: write $%02X = $%02X at offset $%02X" off v (or sel 0)))
        (recur more sel read? old)))))

(defn- checked [plan]
  (when-let [m (check-plan plan)] (items/refuse! m :whitelist))
  plan)


;;; Read

(defn read-plan
  "Return the plan that reads the offsets `$00`..`$08` (tags `[:off n]`)."
  []
  (checked {:enter enter-steps
            :body  (vec (mapcat (fn [off]
                                  (concat (select-steps off)
                                          [[:r 0x1F 6 [:off off]] [:cyc wait]]))
                                read-offsets))
            :exit  exit-steps}))

(defn decode-read
  "Decode the `by-tag` map of a `read-plan` result. Return `{:image {offset
  byte}}`, or `{:error text}` on a missing read."
  [by-tag]
  (let [image (into {} (keep (fn [off] (when-some [v (get by-tag [:off off])] [off v])))
                    read-offsets)]
    (if (= (count image) (count read-offsets))
      {:image image}
      {:error "incomplete reply"})))


;;; Custom model flags

(defn custom-variant?
  "True when `variant` selects a custom model."
  [variant]
  (contains? custom-flag-offsets variant))

(defn custom-flags-plan
  "Return the plan that reads the flags of custom model `variant` (5..7, tag
  `:custom-flags`). Throw `ex-info` (`:refused true`) for another variant."
  [variant]
  (let [off (get custom-flag-offsets variant)]
    (when-not off
      (items/refuse! (format "variant %s is no custom model" variant) :variant))
    (checked {:enter enter-steps
              :body  (vec (concat (select-steps off)
                                  [[:r 0x1F 6 :custom-flags] [:cyc wait]]))
              :exit  exit-steps})))

(defn check-custom-model
  "Judge the flags byte `flags` (bit 0 enabled, bit 1 8580 core) of custom
  model `variant` for a request of SID type `type`. Return nil when allowed,
  else the refusal text."
  [variant type flags]
  (let [n    (- variant 4)
        core (when flags (if (bit-test flags 1) :mos8580 :mos6581))]
    (cond
      (nil? flags)
      (format "The flags of custom model %d were not read" n)

      (not (bit-test flags 0))
      (format "Custom model %d is disabled in the chip" n)

      (not= core type)
      (format "Custom model %d has the %s core, select that SID type"
              n (if (= :mos8580 core) "8580" "6581")))))


;;; Write

(defn- planned-bytes
  "Return a sorted {offset byte} of the offsets `wishes` touch, merged into
  the register image `old`. Throw a refusal when an old byte is missing."
  [old wishes]
  (reduce (fn [acc [id v]]
            (let [{:keys [off mask shift]} (items/item items id)
                  o (get acc off (get old off))]
              (when (nil? o)
                (items/refuse! (format "the current byte of offset $%02X was not read" off)
                               :no-old))
              (assoc acc off (bit-or (bit-and o (bit-xor mask 0xFF))
                                     (bit-and (bit-shift-left v shift) mask)))))
          (sorted-map)
          wishes))

(defn write-plan
  "Return the plan that writes the items `wishes` ({item-id value}) on top of
  the register image `old`. Per touched offset: guard the old byte with an
  `:expect`, write the merged byte, read it back (tag `[:post offset]`).
  Throw `ex-info` (`:refused true`) for anything not allowed."
  [old wishes]
  (items/check-values! items wishes)
  (checked
   {:enter enter-steps
    :body  (vec (mapcat (fn [[off v]]
                          (concat (select-steps off)
                                  [[:r 0x1F 6] [:expect (get old off)] [:cyc wait]]
                                  (select-steps off)
                                  (write-steps 0x1F v)
                                  (select-steps off)
                                  [[:r 0x1F 6 [:post off]] [:cyc wait]]))
                        (planned-bytes old wishes)))
    :exit  exit-steps}))

(defn try-write-plan
  "Like `write-plan`, return `{:plan p :want {offset byte}}` or `{:error
  msg}`."
  [old wishes]
  (try {:plan (write-plan old wishes)
        :want (planned-bytes old wishes)}
       (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))

(defn verify-write
  "Compare the readback in `by-tag` with the written bytes `want`. Return
  `{:ok bool :after image :mismatches [text ...]}`, `:after` being `old` with
  the bytes read back."
  [old by-tag want]
  (let [got (into {} (keep (fn [off] (when-some [v (get by-tag [:post off])] [off v])))
                  (keys want))
        mm  (vec (for [[off w] want
                       :let [v (get got off)]
                       :when (not= w v)]
                   (format "offset $%02X wrote $%02X, read %s" off w
                           (if v (format "$%02X" v) "nothing"))))]
    {:ok (empty? mm) :after (merge old got) :mismatches mm}))
