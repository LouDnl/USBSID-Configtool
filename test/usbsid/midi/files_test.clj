(ns usbsid.midi.files-test
  (:require
   [clojure.data.json :as json]
   [clojure.test :refer [deftest is testing]]
   [usbsid.midi.files :as f]
   [usbsid.midi.sysex :as sx]))

(def entries
  (into (sorted-map) (map (fn [i] [i (case i 0 10 1 11 5 20 60 99 nil)])) (range 64)))

(deftest json-round-trip
  (let [text (f/preset-json entries)
        data (json/read-str text)]
    (testing "wire shape"
      (is (= "usbsid-ccmap" (get data "format")))
      (is (= 1 (get data "version")))
      (is (= 52 (count (get data "map"))))
      (is (= 10 (get-in data ["map" "NOTE"])))
      (is (nil? (get-in data ["map" "NOIS"])))
      (is (not (contains? (get data "map") (nth sx/id-names 60)))))
    (testing "text parses back to the assigned ids"
      (is (= {:plan {0 10 1 11 5 20}} (f/parse-preset text))))))

(deftest parse-errors
  (is (= {:error :bad-json} (f/parse-preset "{not json")))
  (is (= {:error :not-a-preset} (f/parse-preset "[1,2]")))
  (is (= {:error :not-a-preset} (f/parse-preset "{\"format\":\"x\",\"version\":1,\"map\":{}}")))
  (is (= {:error :unknown-name :name "ZZZZ"}
         (f/parse-preset "{\"format\":\"usbsid-ccmap\",\"version\":1,\"map\":{\"ZZZZ\":3}}")))
  (is (= :illegal-number
         (:error (f/parse-preset "{\"format\":\"usbsid-ccmap\",\"version\":1,\"map\":{\"NOTE\":200}}"))))
  (is (= :duplicate
         (:error (f/parse-preset "{\"format\":\"usbsid-ccmap\",\"version\":1,\"map\":{\"NOTE\":5,\"PWM\":5}}"))))
  (testing "null entries are skipped"
    (is (= {:plan {}} (f/parse-preset "{\"format\":\"usbsid-ccmap\",\"version\":1,\"map\":{\"NOTE\":null}}")))))
