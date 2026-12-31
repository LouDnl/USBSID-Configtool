;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; skpico_plan.clj (Configtool)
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


(ns usbsid.sid.skpico-plan
  "SIDKick-pico settings as `usbsid.sid.bus` plans: item tables, decode, read
  and write plans. Pure, no driver, no JavaFX.

  The chip holds a profile of 64 bytes, read and written as a whole. A write
  is applied to chip RAM, the flash save runs through CLONE_SYNC only.
  Two firmware lines exist, regular and Ultimate64, told apart by byte 11 of
  the version string. Item tables and value names differ per line.

  A register image is `{:cfg [64 bytes] :version [32 bytes] :u64 bool}`.

  `$1f = $FF` opens config mode and the version bytes are selected with `$1e`
  = `$E0`..`$FF`. The chip commands `$1d = $FB`, `$1d = $FF` and `$1f = $FB`
  are never written."
  (:require
   [usbsid.sid.items :as items]))


;;; Item tables

(def ^:private cfg-size 64)
(def ^:private version-size 32)

(def ^:private sid1-names ["6581" "8580" "8580 DigiBoost" "None"])

(def ^:private sid2-names
  ["6581" "8580" "8580 DigiBoost" "None" "FMOpl" "FM passive"])

(def ^:private sid2-names-u64
  ["6581" "8580" "8580 DigiBoost" "None" "6581 pseudo stereo"
   "8580 pseudo stereo" "8580 DigiBoost pseudo stereo"])

(def ^:private sid2-io-names
  "Names of the SID 2 address select of the regular firmware, config byte 10."
  ["CS" "A5" "A8" "A5|A8" "A8" "A8"])

(def sid2-io-u64-text
  "SID 2 io line of the Ultimate64 firmware: no config byte, config byte 10
  holds the SID 2 volume there."
  "A5 (fixed on Ultimate64)")

(defn- text [id label]
  {:id id :label label :kind :text :ro true})

(defn- shown [id label idx names]
  {:id id :label label :kind :enum :range [0 (dec (count names))]
   :labels names :idx idx :ro true})

(defn- number [id label idx hi default]
  {:id id :label label :kind :int :range [0 hi] :idx idx :default default})

(defn- hex [id label idx]
  {:id id :label label :kind :hex :idx idx :ro true})

(defn- table
  "Return the item table of one firmware line."
  [u64?]
  (vec
   (concat
    [(text :line "Firmware line")
     (text :fw-version "Firmware version")
     (shown :sid1-type "SID 1 type" 0 sid1-names)
     (number :sid1-digiboost "SID 1 digiboost" 1 15 12)
     (number :sid1-volume "SID 1 volume" 3 14 14)
     (shown :sid2-type "SID 2 type" 8 (if u64? sid2-names-u64 sid2-names))]
    (if u64?
      [(text :sid2-io "SID 2 io line")]
      [(shown :sid2-io "SID 2 io line" 10 sid2-io-names)])
    (when u64?
      [{:id :sid2-mode :label "SID 2 off / pseudo" :kind :enum :range [3 6]
        :labels sid2-names-u64 :idx 8 :keep-current true}])
    [(number :sid2-digiboost "SID 2 digiboost" 9 15 12)
     (number :sid2-volume "SID 2 volume" (if u64? 10 11) 14 14)]
    (when u64?
      [(number :fm-volume "SFX/FM volume" 11 14 14)])
    [(number :panning "Panning" 12 14 5)
     (number :balance "Balance" 58 14 7)
     {:id :digidetect :label "Digi detect" :kind :enum :range [0 1]
      :labels ["Off" "On"] :idx 61 :default 0}
     (shown :clockspeed "Clock speed" 59 ["985248" "1022727" "1023440"])
     (shown :register-read "Register read" 2 ["Off" "On"])
     (hex :trigger "Paddle trigger" 57)
     (hex :pot-filter "Paddle pot filter" 60)])))

(def regular-items
  "List settings of the regular firmware."
  (table false))

(def u64-items
  "List settings of the Ultimate64 firmware."
  (table true))

(defn items-for
  "Return item table for a firmware line of register image `image`, the
  regular one without an image."
  [image]
  (if (:u64 image) u64-items regular-items))


;;; Decode

(defn version-text
  "Return version string of version bytes `version`, ending at the first
  byte outside `$21`..`$7E`, \"unknown\" when empty."
  [version]
  (let [s (apply str (map char (take-while #(<= 0x21 % 0x7E) version)))]
    (if (seq s) s "unknown")))

(defn values
  "Return the value map of register image `image`."
  [{:keys [cfg version u64] :as image}]
  (into (cond-> {:line       (if u64 "Ultimate64" "Regular")
                 :fw-version (version-text version)}
          u64 (assoc :sid2-io sid2-io-u64-text))
        (keep (fn [{:keys [id idx kind]}]
                (when-some [b (when idx (get cfg idx))]
                  [id (if (= :hex kind) (format "$%02X" b) b)])))
        (items-for image)))


;;; Blocks

(def ^:private sel-reg 0x1E)
(def ^:private data-reg 0x1D)
(def ^:private mode-reg 0x1F)

(def ^:private extend-step [:w data-reg 0xFA 6])

(def ^:private raw-signature
  "Version bytes 0..5 as read, before the OR."
  [0x53 0x4B 0x10 0x09 0x03 0x0F])

(def ^:private signature
  "Version bytes 0..5 after the OR: `SKpico`."
  [0x53 0x4B 0x70 0x69 0x63 0x6F])

(def exit-steps
  "Leave config mode."
  [[:w mode-reg 0xFD 6]])

(def apply-exit-steps
  "Leave config mode and wait for an applied profile."
  [[:w mode-reg 0xFD 6] [:ms 5]])


;;; Plan guard

(defn check-plan
  "Return a refusal message when `plan` could leave the SKPico whitelist, else
  nil. `$1f` takes the enter value in ENTER and a leave value in EXIT, `$1e`
  one profile select after any version selects, `$1d` its extend value before
  a select and after it 64 profile bytes below `$FA` followed by an apply."
  [{:keys [enter body exit]}]
  (if-not (contains? #{exit-steps apply-exit-steps} (vec exit))
    "refused: the plan has no exit block"
    (let [steps (for [[block block-steps] [[:enter enter] [:body body] [:exit exit]]
                      [kind off v] block-steps
                      :when (= :w kind)]
                  [block off v])]
      (loop [[[block off v :as step] & more] steps
             selected? false, applied? false, n 0]
        (if-not step
          (when (and (pos? n) (not applied?))
            "refused: the SKPico profile write has no apply")
          (let [refused (format "refused: write $%02X = $%02X is outside the whitelist" off v)]
            (condp = off
              mode-reg
              (if (or (and (= 0xFF v) (= :enter block))
                      (and (= 0xFD v) (= :exit block)))
                (recur more selected? applied? n)
                refused)

              sel-reg
              (cond
                (and (not selected?) (= 0 v))  (recur more true applied? n)
                (and (not selected?) (>= v 0xE0)) (recur more selected? applied? n)
                :else refused)

              data-reg
              (cond
                (not selected?)
                (if (= 0xFA v) (recur more selected? applied? n) refused)

                applied? refused

                (< v 0xFA)
                (if (< n cfg-size) (recur more selected? applied? (inc n)) refused)

                (and (= 0xFE v) (= cfg-size n)) (recur more selected? true n)

                :else refused)

              refused)))))))

(defn- checked [plan]
  (when-let [m (check-plan plan)] (items/refuse! m :whitelist))
  plan)


;;; Read

(defn read-plan
  "Return a plan that reads version string (tags `[:ver n]`, with the
  identity check) and profile (tags `[:cfg n]`)."
  []
  (checked
   {:enter (vec (concat
                 [[:w mode-reg 0xFF 6] extend-step [:cyc 10] extend-step]
                 (mapcat (fn [j]
                           (cond-> [[:w sel-reg (+ 0xE0 j) 6]
                                    [:cyc 10]
                                    [:r data-reg 4 [:ver j]]]
                             (< j (count raw-signature))
                             (conj [:expect (raw-signature j)])))
                         (range version-size))
                 [[:cyc 10] extend-step extend-step]))
    :body  (into [[:w sel-reg 0x00 6]]
                 (map (fn [i] [:r data-reg 4 [:cfg i]]))
                 (range cfg-size))
    :exit  exit-steps}))

(defn decode-read
  "Decode the `by-tag` map of a `read-plan` result. Return `{:image {:cfg
  :version :u64}}`, or `{:error text}` on a missing read or another identity."
  [by-tag]
  (let [ver (mapv #(get by-tag [:ver %]) (range version-size))
        cfg (mapv #(get by-tag [:cfg %]) (range cfg-size))]
    (if (some nil? (concat ver cfg))
      {:error "incomplete reply"}
      (let [ver (reduce (fn [v j] (update v j bit-or 0x60)) ver [2 3 4 5])]
        (if (not= signature (subvec ver 0 6))
          {:error "identity check failed: the version string does not start with SKpico"}
          {:image {:cfg cfg :version ver :u64 (= 0x55 (ver 11))}})))))


;;; Write

(defn- profile-error
  "Return a message when the profile `cfg` of a firmware line may not be
  written, else nil."
  [cfg u64?]
  (cond
    (not= cfg-size (count cfg))
    "the current profile was not read"

    (not-every? #(and (integer? %) (<= 0 % 0xF9)) cfg)
    "a profile byte of $FA or higher is a chip command, the profile is not written"

    (or (> (cfg 0) 3) (> (cfg 8) (if u64? 6 5)))
    (format (str "profile type bytes $%02X $%02X are outside the range of the "
                 "firmware line, the profile is not written")
            (cfg 0) (cfg 8))))

(defn- new-profile
  "Return profile of `image` with items `wishes` ({item-id value})
  replaced. Throw a refusal for anything not allowed."
  [{:keys [cfg u64] :as image} wishes]
  (let [table (items-for image)
        cfg   (vec cfg)]
    (items/check-values! table wishes)
    (when-let [m (profile-error cfg u64)] (items/refuse! m :profile))
    (reduce (fn [c [id v]] (assoc c (:idx (items/item table id)) v))
            cfg
            wishes)))

(defn write-plan
  "Return a plan that writes a whole profile of `image`, the freshly read
  register image, with items `wishes` ({item-id value}) replaced, and
  applies it. Throw `ex-info` (`:refused true`) for anything not allowed."
  [image wishes]
  (let [cfg (new-profile image wishes)]
    (checked
     {:enter [[:w mode-reg 0xFF 6] extend-step [:w sel-reg 0x00 6]]
      :body  (conj (mapv (fn [b] [:w data-reg b 6]) cfg)
                   [:w data-reg 0xFE 6])
      :exit  apply-exit-steps})))

(defn try-write-plan
  "Like `write-plan`, return `{:plan p :want {index byte}}` or `{:error
  msg}`. `:want` holds the changed profile bytes."
  [image wishes]
  (try (let [plan (write-plan image wishes)
             cfg  (new-profile image wishes)
             table (items-for image)]
         {:plan plan
          :want (into (sorted-map)
                      (map (fn [id]
                             (let [i (:idx (items/item table id))] [i (cfg i)])))
                      (keys wishes))})
       (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))

(defn verify-write
  "Compare register image `after`, read after a write, with the changed
  bytes `want`. Other bytes are not compared, the board rewrites some of them.
  Return `{:ok bool :after after :mismatches [text ...]}`."
  [after want]
  (let [mm (vec (for [[i w] want
                      :let [v (get (:cfg after) i)]
                      :when (not= w v)]
                  (format "profile byte %d wrote $%02X, read %s" i w
                          (if v (format "$%02X" v) "nothing"))))]
    {:ok (empty? mm) :after after :mismatches mm}))

(defn line-change
  "Return a message when the register images `old` and `new` belong to
  different firmware lines, else nil."
  [old new]
  (when (and old (not= (:u64 old) (:u64 new)))
    "the firmware line changed since the last read, check the staged values"))


;;; Warnings

(def pseudo-stereo-text
  "Pseudo stereo in one socket uses one output channel only.")

(def profile-type-text
  (str "SID 2 off and pseudo stereo change the chip profile only: the board "
       "config keeps its SID type, Sync on a dual SID socket overwrites this "
       "setting."))

(def sid2-none-text
  (str "The board has dual SID on for this socket but the chip SID 2 type is "
       "none, writes for SID 2 likely reach SID 1."))

(defn warnings
  "Return warning texts of register image `image` with the staged items
  `staged` (may be nil) on a socket with dual SID `dualsid?`."
  [{:keys [cfg u64] :as image} staged dualsid?]
  (if-not image
    []
    (let [current (get cfg 8)
          wish    (when u64 (get staged :sid2-mode))
          types   (remove nil? [current wish])]
      (cond-> []
        (and u64 (some #(<= 4 % 6) types))     (conj pseudo-stereo-text)
        (and wish (not= wish current))         (conj profile-type-text)
        (and dualsid? (some #(= 3 %) types))   (conj sid2-none-text)))))

(defn write-notes
  "Return warning texts to report after writing items `wishes`, with
  `after` as register image read back (nil when unknown)."
  [after wishes dualsid?]
  (vec (concat (when (contains? wishes :sid2-mode) [profile-type-text])
               (warnings after nil dualsid?))))
