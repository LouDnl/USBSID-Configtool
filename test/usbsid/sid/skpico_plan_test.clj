(ns usbsid.sid.skpico-plan-test
  "SIDKick-pico item tables, plans, guard and warnings"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.skpico-plan :as plan]))

(defn- profile
  "Return the default profile of a firmware line."
  [u64?]
  (reduce (fn [c [i v]] (assoc c i v))
          (vec (repeat 64 0))
          {0 1, 1 12, 2 1, 3 14, 8 3, 9 12, 10 (if u64? 14 0), 11 14,
           12 5, 58 7, 60 15}))

(defn- raw-version
  "Return 32 version bytes as the chip sends them."
  [u64?]
  (let [text (str "SKpico0.30/" (if u64? "UDAC64" "DAC64"))
        bs   (vec (take 32 (concat (map int text) (repeat 0))))]
    (reduce (fn [v [i b]] (assoc v i b)) bs {2 0x10, 3 0x09, 4 0x03, 5 0x0F})))

(defn- by-tag [u64? cfg]
  (merge (into {} (map-indexed (fn [i b] [[:ver i] b])) (raw-version u64?))
         (into {} (map-indexed (fn [i b] [[:cfg i] b])) cfg)))

(defn- image [u64? & {:as changes}]
  (:image (plan/decode-read
           (by-tag u64? (reduce (fn [c [i v]] (assoc c i v)) (profile u64?) changes)))))

(defn- steps [{:keys [enter body exit]}] (concat enter body exit))

(def ^:private forbidden #{[0x1D 0xFB] [0x1D 0xFF] [0x1F 0xFB]})

(defn- forbidden-writes [p]
  (for [[k off v] (steps p) :when (and (= :w k) (forbidden [off v]))] [off v]))

(defn- data-bytes
  "Return the profile bytes a write plan sends."
  [p]
  (mapv #(nth % 2) (butlast (:body p))))

;;; Read

(deftest read-plan-shape
  (let [p (plan/read-plan)]
    (is (nil? (bus/validate-plan p)))
    (is (= [[:w 0x1F 0xFF 6] [:w 0x1D 0xFA 6] [:cyc 10] [:w 0x1D 0xFA 6]
            [:w 0x1E 0xE0 6] [:cyc 10] [:r 0x1D 4 [:ver 0]] [:expect 0x53]]
           (subvec (:enter p) 0 8)))
    (is (= (range 0xE0 0x100)
           (for [[k off v] (:enter p) :when (and (= :w k) (= 0x1E off))] v)))
    (is (= [[:cyc 10] [:w 0x1D 0xFA 6] [:w 0x1D 0xFA 6]]
           (vec (take-last 3 (:enter p)))))
    (is (= [0x53 0x4B 0x10 0x09 0x03 0x0F]
           (for [[k v] (:enter p) :when (= :expect k)] v)))
    (is (= [:w 0x1E 0x00 6] (first (:body p))))
    (is (= (for [i (range 64)] [:r 0x1D 4 [:cfg i]]) (rest (:body p))))
    (is (= [[:w 0x1F 0xFD 6]] (:exit p)))
    (is (empty? (forbidden-writes p)))))

(deftest decode-tells-the-lines-apart
  (let [reg (image false)
        u64 (image true)]
    (is (false? (:u64 reg)))
    (is (true? (:u64 u64)))
    (is (= "SKpico0.30/DAC64" (:fw-version (plan/values reg))))
    (is (= "SKpico0.30/UDAC64" (:fw-version (plan/values u64))))
    (is (= "Regular" (:line (plan/values reg))))
    (is (= "Ultimate64" (:line (plan/values u64))))
    (is (= plan/sid2-io-u64-text (:sid2-io (plan/values u64))))
    (is (= 14 (:sid2-volume (plan/values reg))))
    (is (= 14 (:sid2-volume (plan/values u64))))
    (is (nil? (:fm-volume (plan/values reg))))
    (is (= "$0F" (:pot-filter (plan/values reg))))))

(deftest sid2-io-line-is-shown-on-both-lines
  (let [item (fn [t] (first (filter #(= :sid2-io (:id %)) t)))]
    (testing "regular: config byte 10, read only"
      (is (= 10 (:idx (item plan/regular-items))))
      (is (:ro (item plan/regular-items)))
      (is (= "A5" (nth (:labels (item plan/regular-items)) 1)))
      (is (= 0 (:sid2-io (plan/values (image false)))))
      (is (= 1 (:sid2-io (plan/values (assoc-in (image false) [:cfg 10] 1))))))
    (testing "Ultimate64: no config byte, fixed text"
      (is (nil? (:idx (item plan/u64-items))))
      (is (= "A5 (fixed on Ultimate64)" (:sid2-io (plan/values (image true))))))))

(deftest decode-errors
  (is (= "incomplete reply"
         (:error (plan/decode-read (dissoc (by-tag false (profile false)) [:cfg 63])))))
  (is (re-find #"identity check failed"
               (:error (plan/decode-read
                        (assoc (by-tag false (profile false)) [:ver 0] 0x54)))))
  (is (= "unknown" (plan/version-text [0x20 0x41]))))

;;; Items

(defn- writable [table]
  (into {} (keep (fn [i] (when-not (:ro i) [(:id i) (:idx i)]))) table))

(deftest writable-items-per-line
  (is (= {:sid1-digiboost 1 :sid1-volume 3 :sid2-digiboost 9 :sid2-volume 11
          :panning 12 :balance 58 :digidetect 61}
         (writable plan/regular-items)))
  (is (= {:sid1-digiboost 1 :sid1-volume 3 :sid2-mode 8 :sid2-digiboost 9
          :sid2-volume 10 :fm-volume 11 :panning 12 :balance 58 :digidetect 61}
         (writable plan/u64-items)))
  (testing "value names of the SID 2 type differ"
    (let [labels (fn [t] (:labels (first (filter #(= :sid2-type (:id %)) t))))]
      (is (= "FMOpl" (nth (labels plan/regular-items) 4)))
      (is (not-any? #(re-find #"FM" %) (labels plan/u64-items))))))

;;; Write

(deftest write-sends-the-whole-profile
  (let [old (image false)
        p   (plan/write-plan old {:sid1-volume 10})]
    (is (nil? (bus/validate-plan p)))
    (is (= [[:w 0x1F 0xFF 6] [:w 0x1D 0xFA 6] [:w 0x1E 0x00 6]] (:enter p)))
    (is (= 65 (count (:body p))))
    (is (= [:w 0x1D 0xFE 6] (last (:body p))))
    (is (= (assoc (:cfg old) 3 10) (data-bytes p)))
    (is (= [[:w 0x1F 0xFD 6] [:ms 5]] (:exit p)))
    (is (every? #(= :w (first %)) (concat (:enter p) (:body p))))))

(deftest volume-index-follows-the-line
  (is (= (assoc (profile false) 11 7)
         (data-bytes (plan/write-plan (image false) {:sid2-volume 7}))))
  (is (= (assoc (profile true) 10 7)
         (data-bytes (plan/write-plan (image true) {:sid2-volume 7}))))
  (is (= (assoc (profile true) 11 5)
         (data-bytes (plan/write-plan (image true) {:fm-volume 5}))))
  (is (= (assoc (profile true) 8 6)
         (data-bytes (plan/write-plan (image true) {:sid2-mode 6}))))
  (is (= {11 7} (:want (plan/try-write-plan (image false) {:sid2-volume 7})))))

(deftest write-refusals
  (let [err (fn [img wishes] (:error (plan/try-write-plan img wishes)))]
    (is (re-find #"outside" (err (image false) {:sid1-volume 15})))
    (is (re-find #"unknown item" (err (image false) {:fm-volume 5})))
    (is (re-find #"unknown item" (err (image false) {:sid2-mode 3})))
    (is (re-find #"read only" (err (image false) {:sid1-type 1})))
    (is (re-find #"read only" (err (image true) {:sid2-type 3})))
    (is (re-find #"outside" (err (image true) {:sid2-mode 2})))
    (is (re-find #"nothing to write" (err (image false) {})))
    (testing "an unsafe current profile is never written back"
      (doseq [b [0xFA 0xFB 0xFE 0xFF]]
        (is (re-find #"chip command" (err (image false 20 b) {:panning 1})) b))
      (is (re-find #"outside the range" (err (image false 0 4) {:panning 1})))
      (is (re-find #"outside the range" (err (image false 8 6) {:panning 1})))
      (is (re-find #"outside the range" (err (image true 8 7) {:panning 1})))
      (is (nil? (err (image true 8 6) {:panning 1}))))
    (is (re-find #"not read" (err {:cfg [1 2] :u64 false} {:panning 1})))))

(deftest no-plan-holds-a-chip-command
  (doseq [u64? [false true]
          {:keys [id ro] [lo hi] :range} (plan/items-for {:u64 u64?})
          :when (not ro)
          v [lo hi]]
    (is (empty? (forbidden-writes (plan/write-plan (image u64?) {id v}))) [u64? id v])))

(deftest guard
  (let [good (plan/write-plan (image false) {:panning 1})
        body (fn [f] (plan/check-plan (update good :body f)))]
    (is (nil? (plan/check-plan good)))
    (is (nil? (plan/check-plan (plan/read-plan))))
    (doseq [[off v] forbidden]
      (is (some? (body #(assoc % 0 [:w off v 6]))) [off v])
      (is (some? (plan/check-plan (update good :enter conj [:w off v 6]))) [off v]))
    (is (re-find #"no apply" (body #(vec (butlast %)))))
    (is (some? (body #(into [[:w 0x1D 0 6]] %))))
    (is (some? (body #(conj % [:w 0x1D 0 6]))))
    (is (some? (body #(assoc % 5 [:w 0x1D 0xFA 6]))))
    (is (some? (body #(conj % [:w 0x1E 0x00 6]))))
    (is (some? (body #(conj % [:w 0x00 0x00 6]))))
    (is (re-find #"no exit block" (plan/check-plan (assoc good :exit []))))))

;;; Warnings

(deftest warnings-follow-line-values-and-socket
  (let [pst  plan/pseudo-stereo-text
        prof plan/profile-type-text
        none plan/sid2-none-text]
    (is (= [] (plan/warnings nil nil true)))
    (is (= [] (plan/warnings (image false) nil false)))
    (is (= [none] (plan/warnings (image false) nil true)))
    (is (= [none] (plan/warnings (image true) nil true)))
    (testing "pseudo stereo read or selected, U64 only"
      (is (= [pst] (plan/warnings (image true 8 4) nil false)))
      (is (= [pst prof] (plan/warnings (image true 8 0) {:sid2-mode 6} false)))
      (is (= [] (plan/warnings (image false 8 4) nil false))))
    (testing "selecting none"
      (is (= [prof none] (plan/warnings (image true 8 1) {:sid2-mode 3} true))))
    (testing "an unchanged staged value gives no profile warning"
      (is (= [] (plan/warnings (image true) {:sid2-mode 3} false))))
    (testing "notes after a write"
      (is (= [prof pst] (plan/write-notes (image true 8 5) {:sid2-mode 5} false)))
      (is (= [prof] (plan/write-notes nil {:sid2-mode 3} true)))
      (is (= [] (plan/write-notes (image false) {:panning 1} false))))))

(deftest line-change-is-refused
  (is (nil? (plan/line-change nil (image true))))
  (is (nil? (plan/line-change (image true) (image true))))
  (is (some? (plan/line-change (image false) (image true)))))
