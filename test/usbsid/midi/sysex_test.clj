;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; sysex_test.clj (Configtool)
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

(ns usbsid.midi.sysex-test
  "Golden vector tests for the CC map SysEx codec"
  (:require
   [clojure.string :as string]
   [clojure.test   :refer [deftest is testing]]
   [usbsid.midi.sysex :as sx]))

(defn- hex
  "Parse a space separated hex string into a vector of ints."
  [s]
  (mapv #(Integer/parseInt % 16) (string/split s #"\s+")))

;; Vectors produced by the reference Python builders. DATA frames are built
;; with the firmware nibble encoding (high nibble first).
(def data-page-0
  (hex (str "f0 50 2e 00 00 00 07 04 00 02 00 03 00 04 0f 0f 00 06 00 07 00 08 00 09 "
            "00 0a 00 0b 00 0c 00 0d 00 0e 00 0f 01 00 01 01 01 02 01 03 01 04 01 05 "
            "01 06 01 07 f7")))
(def data-page-1
  (hex (str "f0 50 2e 01 01 08 01 09 01 0a 01 0b 01 0c 01 0d 01 0e 01 0f 02 00 02 01 "
            "02 02 02 03 02 04 02 05 02 06 02 07 02 08 02 09 02 0a 02 0b 02 0c 02 0d "
            "02 0e 02 0f f7")))
(def data-page-2
  (hex (str "f0 50 2e 02 03 00 03 01 03 02 03 03 03 04 03 05 03 06 03 07 03 08 03 09 "
            "03 0a 03 0b 03 0c 03 0d 03 0e 03 0f 0f 0f 0f 0f 0f 0f 0f 0f 0f 0f 0f 0f "
            "0f 0f 0f 0f f7")))
(def data-page-3
  (hex (str "f0 50 2e 03 " (string/join " " (repeat 48 "0f")) " f7")))

(deftest set-frame-golden
  (is (= (hex "f0 50 2c 03 01 05 f7") (sx/ccmap-set-frame 3 21)))
  (is (= (hex "f0 50 2c 00 00 00 f7") (sx/ccmap-set-frame 0 0)))
  (is (= (hex "f0 50 2c 33 07 04 f7") (sx/ccmap-set-frame 51 116)))
  (is (= (hex "f0 50 2c 07 0f 0f f7") (sx/ccmap-set-frame 7 nil)))
  (is (= 7 (count (sx/ccmap-set-frame 3 21)))))

(deftest set-frame-refusals
  (doseq [[id n reason] [[3 117 :reserved-number] [3 119 :reserved-number]
                         [3 120 :bad-number] [3 -1 :bad-number]
                         [52 5 :fixed-id] [63 5 :fixed-id]
                         [64 5 :bad-id] [-1 5 :bad-id]]]
    (testing (str id " " n)
      (is (= reason (sx/validate-set id n)))
      (is (= reason (:reason (try (sx/ccmap-set-frame id n)
                                  (catch clojure.lang.ExceptionInfo e (ex-data e)))))))))

(deftest legal-numbers
  (is (every? sx/legal-cc? [0 1 116]))
  (is (not-any? sx/legal-cc? [117 118 119 120 127 255 -1 nil "5"])))

(deftest duplicate-detection
  (let [current (assoc (vec (repeat 64 nil)) 3 21 9 40)]
    (is (= :duplicate (sx/validate-set current 4 21)))
    (is (= :duplicate (sx/validate-set (into {} (map-indexed vector current)) 4 40)))
    (is (nil? (sx/validate-set current 3 21)) "rebinding an id to its own number")
    (is (nil? (sx/validate-set current 4 22)))
    (is (nil? (sx/validate-set current 4 nil)))
    (is (= :reserved-number (sx/validate-set current 4 118)))))

(deftest dump-and-reset-golden
  (doseq [p (range 4)]
    (is (= (hex (format "f0 50 2d %02x f7" p)) (sx/ccmap-dump-frame p))))
  (is (= (hex "f0 50 2f 00 f7") (sx/ccmap-reset-frame 0)))
  (is (= (hex "f0 50 2f 01 f7") (sx/ccmap-reset-frame 1)))
  (is (thrown? clojure.lang.ExceptionInfo (sx/ccmap-dump-frame 4)))
  (is (thrown? clojure.lang.ExceptionInfo (sx/ccmap-dump-frame -1)))
  (is (thrown? clojure.lang.ExceptionInfo (sx/ccmap-reset-frame 2))))

(deftest data-parse-golden
  (let [p0 (sx/parse-ccmap-data data-page-0)]
    (is (= 53 (count data-page-0)))
    (is (= 0 (:page p0)))
    (is (= sx/ids-per-page (count (:entries p0))))
    (is (= (range 24) (keys (:entries p0))))
    (is (= [0 116 2 3 4 nil 6 7] (mapv (:entries p0) (range 8))))
    (is (= 23 ((:entries p0) 23))))
  (let [p2 (sx/parse-ccmap-data data-page-2)]
    (is (= 2 (:page p2)))
    (is (= (range 48 72) (keys (:entries p2))))
    (is (= 63 ((:entries p2) 63)))
    (is (nil? ((:entries p2) 64)))))

(deftest data-round-trip
  (let [entries (mapv #(when (odd? %) (* 3 %)) (range 24))
        frame   (sx/ccmap-data-frame 1 entries)
        parsed  (sx/parse-ccmap-data frame)]
    (is (= 53 (count frame)))
    (is (= 1 (:page parsed)))
    (is (= entries (mapv val (:entries parsed))))
    (is (= data-page-0 (sx/ccmap-data-frame
                        0 (mapv #(case % 1 116 5 nil %) (range 24)))))))

(deftest data-refusals
  (let [bad-header   (assoc data-page-0 1 0x51)
        bad-cmd      (assoc data-page-0 2 0x2D)
        bad-start    (assoc data-page-0 0 0xF1)
        bad-end      (assoc data-page-0 52 0x00)
        bad-nibble   (assoc data-page-0 10 0x10)
        bad-page     (assoc data-page-0 3 4)]
    (is (= :bad-length (sx/data-frame-error (pop data-page-0))))
    (is (= :bad-length (sx/data-frame-error (conj data-page-0 0xF7))))
    (is (= :bad-length (sx/data-frame-error [])))
    (is (= :bad-header (sx/data-frame-error bad-header)))
    (is (= :bad-header (sx/data-frame-error bad-cmd)))
    (is (= :bad-header (sx/data-frame-error bad-start)))
    (is (= :bad-terminator (sx/data-frame-error bad-end)))
    (is (= :bad-nibble (sx/data-frame-error bad-nibble)))
    (is (= :bad-page (sx/data-frame-error bad-page)))
    (is (nil? (sx/data-frame-error data-page-0)))
    (doseq [f [(pop data-page-0) bad-header bad-cmd bad-start bad-end bad-nibble bad-page]]
      (is (nil? (sx/parse-ccmap-data f))))))

(deftest assemble-pages
  (let [pages (map sx/parse-ccmap-data [data-page-0 data-page-1 data-page-2 data-page-3])
        m     (sx/assemble-ccmap pages)]
    (is (= 64 (count m)))
    (is (= [0 116 2 3 4 nil 6 7] (subvec m 0 8)))
    (is (= 24 (m 24)))
    (is (= 63 (m 63)))
    (is (= m (sx/assemble-ccmap (reverse pages))) "page order does not matter")
    (is (nil? (sx/assemble-ccmap (take 3 pages))))
    (is (nil? (sx/assemble-ccmap (concat (take 3 pages) [(first pages)]))))
    (is (nil? (sx/assemble-ccmap (conj (vec pages) (first pages)))))))

(deftest preset-round-trip
  (let [ccmap  (-> (vec (repeat 64 nil)) (assoc 0 60 1 61 3 21 51 116 52 117 60 120))
        preset (sx/ccmap->preset ccmap)
        loaded (sx/preset->ccmap preset)]
    (is (= "usbsid-ccmap" (get preset "format")))
    (is (= 1 (get preset "version")))
    (is (= sx/remap-count (count (get preset "map"))))
    (is (= 60 (get-in preset ["map" "NOTE"])))
    (is (nil? (get-in preset ["map" "SUS"])))
    (is (not (contains? (get preset "map") "CEN")))
    (is (= {0 60 1 61 3 21 51 116} (:plan loaded)))
    (is (= 64 (count sx/id-names)))
    (is (= "FMEN" (sx/id-names 51)))))

(deftest preset-refusals
  (let [ok {"format" "usbsid-ccmap" "version" 1 "map" {"NOTE" 60}}]
    (is (= {:plan {0 60}} (sx/preset->ccmap ok)))
    (is (= :not-a-preset (:error (sx/preset->ccmap (assoc ok "format" "x")))))
    (is (= :not-a-preset (:error (sx/preset->ccmap (assoc ok "version" 2)))))
    (is (= :not-a-preset (:error (sx/preset->ccmap (assoc ok "map" [1])))))
    (is (= :not-a-preset (:error (sx/preset->ccmap nil))))
    (is (= {:error :unknown-name :name "CEN"}
           (sx/preset->ccmap (assoc ok "map" {"CEN" 5}))))
    (is (= {:error :unknown-name :name "BOGUS"}
           (sx/preset->ccmap (assoc ok "map" {"BOGUS" 5}))))
    (is (= {:error :illegal-number :name "NOTE"}
           (sx/preset->ccmap (assoc ok "map" {"NOTE" 118}))))
    (is (= {:error :illegal-number :name "NOTE"}
           (sx/preset->ccmap (assoc ok "map" {"NOTE" "5"}))))
    (is (= :duplicate (:error (sx/preset->ccmap (assoc ok "map" {"NOTE" 5 "PWM" 5})))))
    (is (= {:plan {}} (sx/preset->ccmap (assoc ok "map" {"NOTE" nil}))))))
