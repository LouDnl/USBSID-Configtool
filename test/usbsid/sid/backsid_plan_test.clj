(ns usbsid.sid.backsid-plan-test
  "BackSID read plan, guard and decode"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.backsid-plan :as plan]
   [usbsid.sid.bus :as bus]))

(defn- by-tag [replies]
  (into {:major 1 :minor 2 :patch 3 :hw 0x0A}
        (map-indexed (fn [i v] [[:filter i] v]))
        replies))

(deftest read-plan-shape
  (let [p (plan/read-plan)]
    (is (nil? (bus/validate-plan p)))
    (is (empty? (:enter p)))
    (is (empty? (:exit p)))
    (is (= [[:w 0x1B 0x03 6] [:ms 33] [:r 0x1F 6 [:filter 0]]] (subvec (:body p) 0 3)))
    (is (= [3 3 3 3 0x40 0x41 0x42 0x45]
           (for [[k _ v] (:body p) :when (= :w k)] v)))
    (is (every? #(= 0x1B (second %)) (filter #(= :w (first %)) (:body p))))))

(deftest guard
  (is (nil? (plan/check-plan (plan/read-plan))))
  (doseq [i [0 1 2 4 5 0x43 0xFF]]
    (is (some? (plan/check-plan {:body [[:w 0x1B i 6]]})) i))
  (doseq [off [0x1C 0x1D 0x1E]]
    (is (some? (plan/check-plan {:body [[:w off 3 6]]})) off))
  (is (re-find #"no exit block" (plan/check-plan {:exit [[:w 0x1B 3 6]]}))))

(deftest decode-filter
  (testing "two equal replies in a row"
    (doseq [[replies v] [[[0 0 0 0] 0] [[2 2 2 2] 2] [[1 1 1 1] 1] [[0 2 2 0] 2]]]
      (is (= v (get-in (plan/decode-read (by-tag replies)) [:image :filter])) replies)))
  (testing "unstable or unknown replies"
    (doseq [replies [[0 2 0 2] [9 9 9 9]]]
      (is (= "unstable read of the filter type"
             (:error (plan/decode-read (by-tag replies))))
          replies)))
  (is (= "incomplete reply" (:error (plan/decode-read (dissoc (by-tag [0 0 0 0]) :hw))))))

(deftest values-are-read-only
  (is (= {:filter 1 :fw-version "1.2.3" :hw-rev "$0A"}
         (plan/values (:image (plan/decode-read (by-tag [1 1 1 1]))))))
  (is (every? :ro plan/items))
  (is (= "Mixed" (nth (:labels (first plan/items)) 1))))
