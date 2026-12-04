(ns usbsid.sid.fpgasid-parse-test
  "READ_CLONECHIP FPGASID reply parser tests against firmware byte layout"
  (:require
   [clojure.test :refer [deftest is]]
   [usbsid.sid.fpgasid :as f]))

(defn- reply
  "Build 64 byte reply from `{offset value}`, framed `A5 7F .. 8F FF`."
  [m]
  (let [v (reduce-kv assoc (vec (repeat 64 0)) (merge {0 0xA5 1 0x7F 62 0x8F 63 0xFF} m))]
    (byte-array (map unchecked-byte v))))

(def ^:private layout
  (merge {2 0xF5 3 0x1D 4 0x05 5 0x0A 6 0x14 7 0x0F 8 0x01 9 0x02 10 0x03 11 0x04
          12 0x03 13 0x2A}
         (zipmap (range 14 22) [0x80 0x98 0x02 0x14 0x89 0xFF 0x65 0x00])
         (zipmap (range 22 34) (range 0xA1 0xAD))))

(deftest parses-firmware-layout
  (let [r (f/parse-read-buffer (reply layout))]
    (is (:verified r))
    (is (= ["F51D" 5 10 0x14 0x0F] [(:id r) (:cpld r) (:fpga r) (:pca r) (:select_pins r)]))
    (is (= [1 2 3 4] [(:idxa r) (:idxb r) (:flta r) (:fltb r)]))
    (is (< (Math/abs (- 1.0125 (double (:frequency r)))) 1e-6))
    (is (= "8098021489FF6500" (:unique_id r)))
    (is (= [0x80 0x98 0x02 0x14 0x89 0xFF 0x65 0x00]
           (mapv #(r (keyword (str "unique_id_" %))) (range 1 9))))
    (is (= {:1a [0xA1 0xA2 0xA3] :1b [0xA4 0xA5 0xA6] :2a [0xA7 0xA8 0xA9] :2b [0xAA 0xAB 0xAC]}
           (:index r)))
    (is (= [["A" 1 0xA1] ["A" 2 0xA4] ["B" 1 0xA7] ["B" 2 0xAA]]
           (mapv #(let [c (r %)] [(:slot c) (:sidno c) (bit-and 0xFF (:digifx c))])
                 [:sid1 :sid2 :sid3 :sid4])))))

(deftest bad-framing-unverified
  (is (false? (:verified (f/parse-read-buffer (reply (assoc layout 1 0x00)))))))

(deftest dev-buffer-matches-layout
  (let [r (f/parse-read-buffer f/dev-buffer)]
    (is (:verified r))
    (is (= "8098021489FF6500" (:unique_id r)))
    (is (= {:1a [0x52 0x14 0x01] :1b [0xDF 0x65 0x00] :2a [0x52 0x00 0x00] :2b [0 0 0]}
           (:index r)))))
