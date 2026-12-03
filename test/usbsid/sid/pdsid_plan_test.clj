(ns usbsid.sid.pdsid-plan-test
  "PDsid read plan, decode and whitelist"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.items :as items]
   [usbsid.sid.pdsid-plan :as plan]))

(deftest read-plan-steps
  (is (= {:enter [[:w 0x1D 0x50 6] [:cyc 4] [:w 0x1E 0x44 6] [:cyc 4]
                  [:r 0x1E 6] [:expect 0x53]]
          :body  [[:r 0x1F 6 [:type 0]] [:r 0x1F 6 [:type 1]] [:r 0x1D 6 :fw]]
          :exit  [[:w 0x1D 0x00 6]]}
         (plan/read-plan)))
  (is (nil? (bus/validate-plan (plan/read-plan)))))

(deftest decode-takes-two-equal-type-bits
  (testing "bit 0 decides"
    (is (= {:image {:type 0x01 :fw 0x91}}
           (plan/decode-read {[:type 0] 0x01 [:type 1] 0x03 :fw 0x91})))
    (is (= {:type 1 :fw-version "$91 145"} (plan/values {:type 0x03 :fw 0x91})))
    (is (= 0 (:type (plan/values {:type 0x00 :fw 0})))))
  (testing "unstable and incomplete reads"
    (is (re-find #"unstable" (:error (plan/decode-read {[:type 0] 0 [:type 1] 1 :fw 0}))))
    (is (= {:error "incomplete reply"} (plan/decode-read {[:type 0] 0 [:type 1] 0})))))

(deftest nothing-is-writable
  (is (not-any? #(items/writable? plan/items (:id %)) plan/items))
  (is (= {} (items/pending plan/items plan/values {1 {:type 1}} {1 {:type 0 :fw 0}}))))

(deftest whitelist
  (let [p (plan/read-plan)
        with (fn [s] (update p :body conj s))]
    (is (nil? (plan/check-plan p)))
    (is (some? (plan/check-plan (with [:w 0x1F 0x01 6]))))
    (is (some? (plan/check-plan (with [:w 0x1E 0x41 6]))))
    (is (some? (plan/check-plan (assoc p :exit []))))))
