(ns usbsid.sid.sidemu-plan-test
  "SIDEmu plans, byte merging and whitelist"
  (:require
   [clojure.test :refer [are deftest is testing]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.items :as items]
   [usbsid.sid.sidemu-plan :as plan]))

(def enter
  [[:w 0x1E 0x42 6] [:cyc 38] [:w 0x1E 0x45 6] [:cyc 38]
   [:w 0x1E 0xFE 6] [:cyc 38] [:w 0x1F 0x00 6] [:cyc 38]
   [:r 0x1F 6] [:expect 0x53] [:cyc 38]])

(def leave [[:w 0x1E 0x42 6] [:cyc 38] [:w 0x1E 0x60 6] [:cyc 38]])

(deftest read-plan-steps
  (let [p (plan/read-plan)]
    (is (= enter (:enter p)))
    (is (= leave (:exit p)))
    (is (= [[:w 0x1E 0x00 6] [:cyc 38] [:r 0x1F 6 [:off 0]] [:cyc 38]]
           (vec (take 4 (:body p)))))
    (is (= (range 9) (keep #(when (= :r (first %)) (second (nth % 3))) (:body p))))
    (is (nil? (bus/validate-plan p)))))

(deftest decode
  (let [by-tag (into {} (map (fn [o v] [[:off o] v]) (range 9)
                             [0x8C 0x02 0x11 0x22 0x12 0x34 0x06 0x07 0x59]))
        {:keys [image]} (plan/decode-read by-tag)]
    (is (= {:model 4 :osc1 1 :osc2 0 :osc3 0 :extin 0 :filter 1 :leds 0 :speech 1
            :pot-x 5 :pot-y 9 :test-bits "$11" :test-speed "$22"
            :output-bias "$1234" :jp1 "$06" :jp2 "$07"}
           (plan/values image)))
    (is (= {:error "incomplete reply"} (plan/decode-read (dissoc by-tag [:off 8]))))))

(deftest merged-bytes
  (are [old id v new] (= new (-> (plan/try-write-plan old {id v}) :want vals first))
    {0 0xFF} :osc2 0 0xEF
    {0 0x04} :filter 1 0x84
    {1 0x02} :leds 1 0x03
    {1 0x03} :speech 0 0x01
    {8 0x09} :pot-x 5 0x59
    {8 0x50} :pot-y 9 0x59))

(deftest write-plan-steps
  (let [p   (plan/write-plan {0x00 0xFF 0x08 0x09} {:pot-x 5 :osc2 0})
        sel (fn [o] [[:w 0x1E o 6] [:cyc 38]])
        block (fn [o old new]
                (concat (sel o) [[:r 0x1F 6] [:expect old] [:cyc 38]]
                        (sel o) [[:w 0x1F new 6] [:cyc 38]]
                        (sel o) [[:r 0x1F 6 [:post o]] [:cyc 38]]))]
    (is (= enter (:enter p)))
    (is (= (vec (concat (block 0x00 0xFF 0xEF) (block 0x08 0x09 0x59))) (:body p)))
    (is (= leave (:exit p)))
    (is (nil? (bus/validate-plan p)))))

(deftest every-value-keeps-protected-bits
  (doseq [old [0x00 0x5A 0xFF]
          {:keys [id off mask ro] [lo hi] :range} plan/items
          :when (not ro)
          v (range lo (inc hi))]
    (let [image {off old}
          {:keys [plan want]} (plan/try-write-plan image {id v})
          new   (get want off)]
      (is (nil? (bus/validate-plan plan)))
      (is (= (bit-and old (bit-xor mask 0xFF)) (bit-and new (bit-xor mask 0xFF)))
          [old id v]))))

(deftest write-refusals
  (let [err (fn [old wishes] (:error (plan/try-write-plan old wishes)))]
    (is (re-find #"nothing to write" (err {0 0} {})))
    (is (re-find #"read only" (err {0 0} {:model 1})))
    (is (re-find #"read only" (err {2 0} {:test-bits 1})))
    (is (re-find #"outside" (err {8 0} {:pot-x 16})))
    (is (re-find #"not read" (err {} {:osc1 1})))))

(deftest whitelist
  (let [p     (plan/write-plan {0x00 0x04} {:filter 1})
        at    (fn [off old new]
                (assoc p :body [[:w 0x1E off 6] [:r 0x1F 6] [:expect old]
                                [:w 0x1F new 6]]))]
    (is (nil? (plan/check-plan p)))
    (is (nil? (plan/check-plan (at 0x00 0x04 0x84))))
    (testing "command, identity, custom model, curve and read only offsets"
      (doseq [off [0xFF 0xFE 0x10 0x11 0xFC 0x02 0x04]]
        (is (some? (plan/check-plan (at off 0 0x01))) off)))
    (testing "protected bits"
      (is (some? (plan/check-plan (at 0x00 0x04 0x85))))
      (is (some? (plan/check-plan (at 0x01 0x00 0x04)))))
    (testing "a write without a guard, a missing exit"
      (is (some? (plan/check-plan (assoc p :body [[:w 0x1E 0x00 6] [:w 0x1F 0x84 6]]))))
      (is (some? (plan/check-plan (assoc p :exit [])))))))

(deftest verify
  (is (= {:ok true :after {0 0x84 8 1} :mismatches []}
         (plan/verify-write {0 0x04 8 1} {[:post 0] 0x84} {0 0x84})))
  (let [r (plan/verify-write {0 0x04} {[:post 0] 0x04} {0 0x84})]
    (is (false? (:ok r)))
    (is (= ["offset $00 wrote $84, read $04"] (:mismatches r)))))

(deftest labels
  (is (= "R5" (items/value-label plan/items :model 4)))
  (is (= 1 (items/coerce-input plan/items :leds "On")))
  (is (= 3 (items/coerce-input plan/items :pot-y 2.6))))

(deftest custom-flags-read
  (doseq [[variant off] [[5 0x10] [6 0x20] [7 0x30]]
          :let [p (plan/custom-flags-plan variant)]]
    (is (= enter (:enter p)))
    (is (= [[:w 0x1E off 6] [:cyc 38] [:r 0x1F 6 :custom-flags] [:cyc 38]] (:body p)))
    (is (= leave (:exit p)))
    (is (nil? (bus/validate-plan p)))
    (is (nil? (plan/check-plan p))))
  (is (every? plan/custom-variant? [5 6 7]))
  (is (not-any? plan/custom-variant? [0 1 4 8 nil]))
  (is (thrown? clojure.lang.ExceptionInfo (plan/custom-flags-plan 4))))

(deftest custom-model-judgement
  (is (nil? (plan/check-custom-model 6 :mos8580 0x03)))
  (is (nil? (plan/check-custom-model 6 :mos6581 0x01)))
  (is (nil? (plan/check-custom-model 5 :mos6581 0x05)))
  (is (= "Custom model 2 is disabled in the chip"
         (plan/check-custom-model 6 :mos6581 0x00)))
  (is (= "Custom model 3 is disabled in the chip"
         (plan/check-custom-model 7 :mos8580 0x02)))
  (is (= "Custom model 1 has the 8580 core, select that SID type"
         (plan/check-custom-model 5 :mos6581 0x03)))
  (is (= "Custom model 1 has the 6581 core, select that SID type"
         (plan/check-custom-model 5 :mos8580 0x01)))
  (is (= "The flags of custom model 1 were not read"
         (plan/check-custom-model 5 :mos6581 nil))))
