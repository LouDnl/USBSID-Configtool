;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; fpgasid_plan.clj (Configtool)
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


(ns usbsid.sid.fpgasid-plan
  "FPGASID settings as `usbsid.sid.bus` plans: item table, register decode,
  diagnostics with the stored slots A and B, read and write plans. Pure, no
  driver, no JavaFX.

  Config mode is entered per SID with cookies at the first SID address of
  the socket: SID 1 `$19=$80 $1a=$65`, SID 2 (swap mode, FPGA revision 7 or
  higher) `$19=$82 $1a=$65`. Every plan ends with `$19=$00 $1a=$00`. Flash
  mode (`$19=$A5`, `$1a=$F7`) is never built and `check-plan` refuses it.
  The chip base is the first SID address of the socket, for both SIDs.")


;;; Constants

(def min-sid2-rev
  "Require this FPGA revision or higher for SID 2 config mode (swap cookie)."
  7)

(def reg-bias   0x1C)
(def reg-digifix 0x1D)
(def reg-stereo 0x1E)
(def reg-mode   0x1F)

(def ^:private cookie-ok
  "Map each allowed `$19` value to the `$1a` value that follows."
  {0x00 0x00, 0xEE 0xAB, 0x80 0x65, 0x82 0x65})


;;; Item table

(def voice-labels
  ["All" ". 2 3" "1 . 3" ". . 3" "1 2 ." ". 2 ." "1 . ." "None"])

(def items
  "List the settings of one SID. Keys: `:id` `:label` `:kind` (`:enum` `:int`)
  `:range` `[lo hi]` `:labels` (enum names by value) `:reg` `:mask` `:shift`
  and flags `:ro` (never written), `:write-only` (no readback), `:sid1-only`
  (chip level, kept in the SID 1 session)."
  [{:id :quick-type :label "Quick type" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :reg reg-mode :mask 0x01 :shift 0 :ro true}
   {:id :filter :label "Filter mode" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :reg reg-mode :mask 0x01 :shift 0 :ro true}
   {:id :crunchy-dac :label "Crunchy DAC" :kind :enum :range [0 1]
    :labels ["On (6581)" "Off (8580)"] :reg reg-mode :mask 0x02 :shift 1}
   {:id :mixed-wave :label "Mixed waveforms" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :reg reg-mode :mask 0x04 :shift 2}
   {:id :reg-delay :label "Register delay" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :reg reg-mode :mask 0x08 :shift 3}
   {:id :readback :label "Register readback" :kind :enum :range [0 3]
    :labels ["Bitrot 6581" "Always value" "Always $00" "Bitrot 8580"]
    :reg reg-mode :mask 0x30 :shift 4}
   {:id :extin :label "EXT IN source" :kind :enum :range [0 3]
    :labels ["Analog" "Disabled" "Other SID" "Digifix"]
    :reg reg-mode :mask 0xC0 :shift 6}
   {:id :digifix :label "Digifix value" :kind :int :range [-128 127]
    :reg reg-digifix :mask 0xFF :shift 0 :write-only true}
   {:id :filter-bias :label "6581 filter bias" :kind :int :range [-8 7]
    :reg reg-bias :mask 0x0F :shift 0}
   {:id :voices :label "Enabled voices" :kind :enum :range [0 7]
    :labels voice-labels :reg reg-stereo :mask 0x70 :shift 4}
   {:id :led-off :label "LED function off" :kind :enum :range [0 1]
    :labels ["On" "Off"] :reg reg-stereo :mask 0x80 :shift 7}
   {:id :output-mode :label "Output mode" :kind :enum :range [0 1]
    :labels ["Two signals" "One signal (mono mix)"]
    :reg reg-stereo :mask 0x08 :shift 3 :sid1-only true}
   {:id :stereo-mode :label "Stereo mode" :kind :enum :range [0 7]
    :labels ["Mono" "SID 2 at $D420" "SID 2 at $D500" "3" "SID 2 at $DE00"
             "5" "6" "7"]
    :reg reg-stereo :mask 0x07 :shift 0 :ro true :sid1-only true}])

(def ^:private by-id (into {} (map (juxt :id identity)) items))

(defn item
  "Return the item map of `id`, nil when unknown."
  [id]
  (get by-id id))

(defn sid-items
  "Return the items that exist for SID `sid` (1 or 2)."
  [sid]
  (vec (remove #(and (= 2 sid) (:sid1-only %)) items)))

(defn writable?
  "True when item `id` may be written (not read only)."
  [id]
  (let [i (item id)] (boolean (and i (not (:ro i))))))


;;; Decode and encode

(defn- sign-extend-4 [v]
  (let [n (bit-and v 0x0F)] (if (>= n 8) (- n 16) n)))

(defn decode-item
  "Return the value of `it` from register image `raw` ({reg byte}), nil when
  the register is missing or the item has no readback."
  [it raw]
  (let [b (get raw (:reg it))]
    (when (and b (not (:write-only it)))
      (let [f (bit-shift-right (bit-and b (:mask it)) (:shift it))]
        (if (= :filter-bias (:id it)) (sign-extend-4 b) f)))))

(defn decode-raw
  "Decode register image `raw` ({`$1c` `$1e` `$1f` byte}) of SID `sid` into a
  value map {item-id value}. Items without a readback are left out."
  [sid raw]
  (into {} (keep (fn [it] (when-some [v (decode-item it raw)] [(:id it) v])))
        (sid-items sid)))

(defn encode-item
  "Return register byte `old` with the bits of `it` set to `v`."
  [it old v]
  (case (:id it)
    :filter-bias (bit-and v 0x0F)
    :digifix     (bit-and v 0xFF)
    (bit-and 0xFF (bit-or (bit-and old (bit-not (:mask it)))
                          (bit-and (bit-shift-left v (:shift it)) (:mask it))))))

(defn value-error
  "Return a message when `v` is not a valid value of item `id` for SID
  `sid`, else nil."
  [sid id v]
  (let [it (item id)]
    (cond
      (nil? it)                       (format "unknown item %s" (pr-str id))
      (:ro it)                        (format "%s is read only" (:label it))
      (and (= 2 sid) (:sid1-only it)) (format "%s is a SID 1 item" (:label it))
      (not (integer? v))              (format "%s needs a whole number" (:label it))
      :else (let [[lo hi] (:range it)]
              (when-not (<= lo v hi)
                (format "%s: %d is outside %d..%d" (:label it) v lo hi))))))

(defn coerce-input
  "Convert widget input `x` for item `id` into a value: an enum label gives
  its index, a number is rounded. Nil when it does not fit."
  [id x]
  (let [it (item id)]
    (cond
      (nil? it)    nil
      (string? x)  (let [i (.indexOf ^java.util.List (vec (:labels it)) x)] (when-not (neg? i) i))
      (number? x)  (long (Math/round (double x)))
      :else        nil)))

(defn value-label
  "Return the display text of value `v` of item `id`."
  [id v]
  (let [it (item id)]
    (cond (nil? v) "-"
          (= :enum (:kind it)) (or (nth (:labels it) v nil) (str v))
          :else (str v))))

(defn leds-value
  "Return the combined `leds` value from the SID 1 and SID 2 `:led-off`."
  [led1 led2]
  (bit-or (if (= 1 led1) 1 0) (if (= 1 led2) 2 0)))


;;; Plan guard

(defn check-plan
  "Return a refusal message when `plan` could leave the FPGASID whitelist,
  else nil. Cookies are limited to leave, diag and config (`$80`, `$82`),
  and writes outside config mode or to registers other than `$1c`..`$1f`
  are refused. Config mode reads are limited to `$1c`, `$1e` and `$1f`. A
  `$1e` write must keep bits 2..0 of the guarded read, a `$1f` write bit 0."
  [{:keys [enter body exit]}]
  (let [leave [[:w 0x19 0 6] [:w 0x1A 0 6]]]
    (if (not= leave (vec exit))
      "refused: the plan has no exit block"
      (loop [steps (concat enter body), pend nil, mode :off, last-r nil
             exp {} ]
        (if-let [[s & more] (seq steps)]
          (let [[kind off val] s]
            (case kind
              :r      (if (and (= mode :cfg) (not (#{reg-bias reg-stereo reg-mode} off)))
                        (format "refused: read $%02X in config mode" off)
                        (recur more pend mode off exp))
              :expect (recur more pend mode last-r (assoc exp last-r off))
              :w (cond
                   (= off 0x19)
                   (if (and (nil? pend) (contains? cookie-ok val))
                     (recur more val mode last-r exp)
                     (if (= val 0xA5)
                       "refused: flash mode ($19 = $A5) is never entered"
                       (format "refused: $19 = $%02X is outside the whitelist" val)))

                   (= off 0x1A)
                   (if (and pend (= val (get cookie-ok pend)))
                     (recur more nil (case pend 0x00 :off 0xEE :diag :cfg) last-r {})
                     (if (= val 0xF7)
                       "refused: flash mode ($1a = $F7) is never entered"
                       (format "refused: $1a = $%02X does not complete a cookie" val)))

                   pend  (format "refused: write to $%02X between the cookie bytes" off)
                   (not= mode :cfg) (format "refused: write $%02X outside config mode" off)
                   (and (= off reg-bias) (<= 0 val 0x0F)) (recur more pend mode last-r exp)
                   (= off reg-digifix) (recur more pend mode last-r exp)
                   (and (= off reg-stereo) (some? (exp reg-stereo))
                        (= 0 (bit-and 7 (bit-xor val (exp reg-stereo)))))
                   (recur more pend mode last-r exp)
                   (and (= off reg-mode) (some? (exp reg-mode))
                        (= 0 (bit-and 1 (bit-xor val (exp reg-mode)))))
                   (recur more pend mode last-r exp)
                   :else (format "refused: write $%02X = $%02X is outside the whitelist" off val))
              (recur more pend mode last-r exp)))
          nil)))))

(defn- refuse! [msg data]
  (throw (ex-info msg (assoc data :refused true))))

(defn- checked
  [plan]
  (when-let [m (check-plan plan)] (refuse! m {:reason :whitelist}))
  plan)


;;; Blocks

(def leave-steps
  "Leave config and diag mode: write a value that is no cookie."
  [[:w 0x19 0x00 6] [:w 0x1A 0x00 6]])

(def ^:private diag-open-steps
  [[:w 0x19 0xEE 6] [:w 0x1A 0xAB 6]])

(def ^:private id-steps
  [[:r 0x00 4] [:expect 0x1D]
   [:r 0x01 4] [:expect 0xF5]])

(def probe-steps
  "Open diag mode, check identifier `$F51D`, read the FPGA revision, leave."
  (vec (concat diag-open-steps
               id-steps
               [[:r 0x03 4 :fpga-rev]]
               leave-steps)))

(defn cookie-steps
  "Return the config mode cookie writes of SID `sid`."
  [sid]
  [[:w 0x19 (if (= 2 sid) 0x82 0x80) 6] [:w 0x1A 0x65 6]])

(defn- sid-gate!
  [sid fpga-rev]
  (when-not (#{1 2} sid) (refuse! (format "bad SID %s" (pr-str sid)) {:reason :bad-sid}))
  (when (and (= 2 sid) (not (and (integer? fpga-rev) (>= fpga-rev min-sid2-rev))))
    (refuse! (format "SID 2 needs FPGA revision %d or higher, this chip has %s"
                     min-sid2-rev (if (integer? fpga-rev) fpga-rev "an unknown revision"))
             {:reason :rev})))

(defn- check-base! [base]
  (when-not (contains? #{0x00 0x20 0x40 0x60} base)
    (refuse! (format "bad chip base %s" (pr-str base)) {:reason :base})))

(defn probe-plan
  "Return the plan that reads the identifier and the FPGA revision (tag
  `:fpga-rev`). `base` is the chip base, applied by the executor."
  [base]
  (check-base! base)
  (checked {:enter [] :body probe-steps :exit leave-steps}))

(defn enter-steps
  "Return the probe steps followed by the config cookies of SID `sid`."
  [sid]
  (into probe-steps (cookie-steps sid)))

(defn read-plan
  "Return the plan that reads `$1c`, `$1e` and `$1f` of SID `sid` in config
  mode (tags `[:reg reg]`, plus `:fpga-rev`). SID 2 needs `fpga-rev`
  (3rd argument) of 7 or more, else `ex-info` is thrown."
  ([base sid] (read-plan base sid nil))
  ([base sid fpga-rev]
   (check-base! base)
   (sid-gate! sid fpga-rev)
   (checked {:enter (enter-steps sid)
             :body  (mapv (fn [r] [:r r 4 [:reg r]]) [reg-bias reg-stereo reg-mode])
             :exit  leave-steps})))

;;; Diagnostics and stored slots

(def stored-slots
  "Map `[slot sid]` to the first register of its three stored bytes (digifix,
  stereo, mode), readable in diag mode."
  {[:a 1] 0x0F, [:a 2] 0x12, [:b 1] 0x15, [:b 2] 0x18})

(def ^:private clock-reads 10)

(def ^:private diag-regs
  "List the diag registers read once: revisions, select pins, unique id,
  stored slots, slot index and filter bias bytes."
  (vec (concat [0x02 0x03 0x0D 0x0E] (range 0x04 0x0C) (range 0x0F 0x1F))))

(defn diag-plan
  "Return the plan that reads the diagnostics and the stored slots A and B in
  one diag mode session (tags `[:diag reg]` and `[:clock n]`). `base` is the
  chip base."
  [base]
  (check-base! base)
  (checked {:enter []
            :body  (vec (concat diag-open-steps
                                id-steps
                                (map (fn [r] [:r r 4 [:diag r]]) diag-regs)
                                (map (fn [n] [:r 0x0C 4 [:clock n]]) (range clock-reads))))
            :exit  leave-steps}))

(defn- signed-byte [v]
  (if (>= v 128) (- v 256) v))

(defn decode-stored
  "Decode the stored bytes `[digifix stereo mode]` of SID `sid` into
  `{:raw bytes :values {item-id value}}`."
  [sid [digifix stereo mode :as raw]]
  {:raw    (vec raw)
   :values (assoc (decode-raw sid {reg-stereo stereo, reg-mode mode})
                  :digifix (signed-byte digifix))})

(defn decode-diag
  "Decode the `by-tag` map of a `diag-plan` result, nil when a read is
  missing. Keys: `:cpld` `:fpga-rev` `:pca` `:select-pins` `:unique-id`
  (hex text) `:clock-us` `:index` and `:bias` (raw bytes per slot) and
  `:stored` ({slot {sid `decode-stored` map}})."
  [by-tag]
  (let [d (fn [r] (get by-tag [:diag r]))
        clocks (map (fn [n] (get by-tag [:clock n])) (range clock-reads))]
    (when (and (every? d diag-regs) (every? some? clocks))
      {:cpld        (d 0x02)
       :fpga-rev    (d 0x03)
       :pca         (d 0x0D)
       :select-pins (d 0x0E)
       :unique-id   (apply str (map #(format "%02X" (d %)) (range 0x04 0x0C)))
       :clock-us    (/ (* (/ (reduce + clocks) (double clock-reads)) 12.5) 1000.0)
       :index       {:a (d 0x1B) :b (d 0x1C)}
       :bias        {:a (d 0x1D) :b (d 0x1E)}
       :stored      (reduce (fn [m [[slot sid] r]]
                              (assoc-in m [slot sid]
                                        (decode-stored sid [(d r) (d (+ r 1)) (d (+ r 2))])))
                            {} stored-slots)})))


;;; Live registers

(defn raw-from-result
  "Return the register image {reg byte} of a read-plan or write-plan result
  `by-tag` map. `kind` is `:reg` (read plan) or `:post` (write verify)."
  [by-tag kind]
  (into {} (keep (fn [r] (when-some [v (get by-tag [kind r])] [r v])))
        [reg-bias reg-stereo reg-mode]))


;;; Write

(defn planned-regs
  "Return {reg byte} of the registers a write of `set` changes, from the
  old register image `old`. `set` is {item-id value}. Throw `ex-info` on an
  invalid value, a read only item, a missing old register or a change of the
  stereo bits (`$1e` bits 2..0) or the filter bit (`$1f` bit 0)."
  [sid old set]
  (doseq [[id v] set]
    (when-let [m (value-error sid id v)] (refuse! m {:reason :value :id id})))
  (let [regs (reduce
              (fn [acc [id v]]
                (let [it (item id) r (:reg it)]
                  (if (#{reg-bias reg-digifix} r)
                    (assoc acc r (encode-item it 0 v))
                    (let [o (get acc r (get old r))]
                      (when (nil? o)
                        (refuse! (format "the current $%02X was not read" r) {:reason :no-old}))
                      (assoc acc r (encode-item it o v))))))
              {} (sort-by (comp :reg item key) set))]
    (when (and (contains? regs reg-stereo) (not= 0 (bit-and 7 (bit-xor (regs reg-stereo) (old reg-stereo)))))
      (refuse! "the write would change the stereo mode bits of $1e" {:reason :stereo-bits}))
    (when (and (contains? regs reg-mode) (not= 0 (bit-and 1 (bit-xor (regs reg-mode) (old reg-mode)))))
      (refuse! "the write would change the filter type bit of $1f" {:reason :filter-bit}))
    regs))

(def write-order
  "List the registers in write order."
  [reg-stereo reg-mode reg-bias reg-digifix])

(defn write-plan
  "Return the plan that writes the items of `values` to SID `sid`. `values`:
  `:set` {item-id value} (read only items refused), `:old` {reg byte} as
  last read (`$1e`, `$1f`) and `:fpga-rev`. The plan opens config mode,
  guards `$1e` and `$1f` with an `:expect` of the old bytes (an outside
  change aborts before any write), writes `$1e`, `$1f`, `$1c`, `$1d` (only
  changed registers, after read-modify-write), reads `$1e`, `$1f`, `$1c`
  back (tags `[:post reg]`, no readback for `$1d`) and leaves config mode.
  Throw `ex-info` (`:refused true`) for anything not allowed."
  [base sid {:keys [set old fpga-rev]}]
  (check-base! base)
  (sid-gate! sid fpga-rev)
  (let [regs (planned-regs sid old set)]
    (when (empty? regs)
      (refuse! "nothing to write" {:reason :empty}))
    (let [guards (for [r [reg-stereo reg-mode] :when (contains? regs r)]
                   [[:r r 4] [:expect (get old r)]])
          writes (for [r write-order :when (contains? regs r)]
                   [:w r (get regs r) 6])
          posts  (for [r [reg-stereo reg-mode reg-bias] :when (contains? regs r)]
                   [:r r 4 [:post r]])]
      (checked {:enter (enter-steps sid)
                :body  (vec (concat (apply concat guards) writes posts))
                :exit  leave-steps}))))

(defn try-write-plan
  "Like `write-plan`, return `{:plan p :regs {reg byte}}` or `{:error msg}`."
  [base sid values]
  (try {:plan (write-plan base sid values)
        :regs (planned-regs sid (:old values) (:set values))}
       (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))

(defn verify-write
  "Compare the readback of a write-plan result `by-tag` with the written
  registers `regs`. Only bits 3..0 of `$1c` are compared. Return
  `{:ok bool :mismatches [{:reg :wrote :read}] :unverified [item-id ...]}`;
  `$1d` has no readback and is listed under `:unverified` as `:digifix`."
  [by-tag regs]
  (let [mm (vec (for [[r w] (sort regs)
                      :when (not= r reg-digifix)
                      :let [v    (get by-tag [:post r])
                            mask (if (= r reg-bias) 0x0F 0xFF)]
                      :when (not (and v (= (bit-and v mask) (bit-and w mask))))]
                  {:reg r :wrote w :read v}))]
    {:ok (empty? mm)
     :mismatches mm
     :unverified (if (contains? regs reg-digifix) [:digifix] [])}))

(defn changed-set
  "Return {item-id value} of the entries of `staged` that differ from
  `read` (value map of the SID). Read only items are dropped; an item
  without a readback (digifix) counts as changed when staged."
  [staged read]
  (into {} (filter (fn [[id v]]
                     (and (writable? id) (not= v (get read id)))))
        staged))

(defn pending
  "Return {sid {item-id value}} of the `staged` values ({sid {item-id
  value}}) that differ from the register images `raws` ({sid {reg byte}}).
  A SID without an image or without a change is left out."
  [staged raws]
  (into {} (keep (fn [[sid values]]
                   (when-let [raw (get raws sid)]
                     (when-let [c (not-empty (changed-set values (decode-raw sid raw)))]
                       [sid c]))))
        staged))
