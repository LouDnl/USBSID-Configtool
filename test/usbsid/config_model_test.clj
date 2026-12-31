;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; config_model_test.clj (Configtool tests)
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

(ns usbsid.config-model-test
  (:require
   [clojure.test         :refer [deftest is testing are]]
   [usbsid.config-model  :as model]))

(deftest rx-ring-version-gate
  (testing "only versions newer than 0.8.1 pass"
    (is (false? (model/rx-ring-version? "0.8.1")))
    (is (false? (model/rx-ring-version? "0.8.0")))
    (is (true?  (model/rx-ring-version? "0.8.2")))
    (is (true?  (model/rx-ring-version? "0.9.0-20261108")))
    (is (true?  (model/rx-ring-version? "1.0.0")))
    (is (true?  (model/rx-ring-version? "v0.10.0")))
    (is (false? (model/rx-ring-version? nil)))
    (is (false? (model/rx-ring-version? "")))
    (is (false? (model/rx-ring-version? "garbage")))))

(deftest inband-version-gate
  (testing "only 0.9.1 and newer pass"
    (is (false? (model/inband-version? "0.9.0")))
    (is (false? (model/inband-version? "0.9.0-20261108")))
    (is (true?  (model/inband-version? "0.9.1")))
    (is (true?  (model/inband-version? "0.9.1-DEV")))
    (is (true?  (model/inband-version? "v0.10.0")))
    (is (true?  (model/inband-version? "1.0.0")))
    (is (false? (model/inband-version? nil)))
    (is (false? (model/inband-version? "")))
    (is (false? (model/inband-version? "garbage")))))

(deftest clock-rate-lookup
  (testing "clock-rate-by-id maps id → key"
    (are [id k] (= k (:key (get model/clock-rate-by-id id)))
      0 :default
      1 :pal
      2 :ntsc
      3 :drean
      4 :ntsc2))
  (testing "clock-rate-by-key maps key → id"
    (are [k id] (= id (:id (get model/clock-rate-by-key k)))
      :default 0
      :pal     1
      :ntsc    2
      :drean   3
      :ntsc2   4)))

(deftest chip-type-lookup
  (testing "chip-type-by-id"
    (are [id k] (= k (:key (get model/chip-type-by-id id)))
      0 :real
      1 :unknown
      2 :skpico
      3 :armsid
      4 :arm2sid
      5 :fpgasid
      9 :sidemu
      10 :tesid))
  (testing "chip-type-by-key"
    (are [k id] (= id (:id (get model/chip-type-by-key k)))
      :real    0
      :unknown 1
      :skpico  2
      :armsid  3)))

(deftest sid-type-lookup
  (testing "sid-type-by-id"
    (are [id k] (= k (:key (get model/sid-type-by-id id)))
      0 :unknown
      1 :na
      2 :mos8580
      3 :mos6581
      4 :fmopl))
  (testing "sid-type-by-key"
    (are [k id] (= id (:id (get model/sid-type-by-key k)))
      :unknown 0
      :na      1
      :mos8580 2
      :mos6581 3
      :fmopl   4)))

(deftest preset-lookup
  (testing "14 presets defined"
    (is (= 14 (count model/presets))))
  (testing "preset-by-id"
    (is (= :single-s1  (:key (get model/preset-by-id 0))))
    (is (= :dual-both  (:key (get model/preset-by-id 2))))
    (is (= :quad       (:key (get model/preset-by-id 7))))
    (is (= :quad-flipmix (:key (get model/preset-by-id 13)))))
  (testing "preset-by-key"
    (is (= 0  (:id (get model/preset-by-key :single-s1))))
    (is (= 7  (:id (get model/preset-by-key :quad))))
    (is (= 13 (:id (get model/preset-by-key :quad-flipmix))))))

(deftest initial-config-valid
  (testing "initial-config has required keys"
    (let [c model/initial-config]
      (is (some? (:clock-rate c)))
      (is (some? (:socket-one c)))
      (is (some? (:socket-two c)))
      (is (some? (:led c)))
      (is (some? (:rgbled c)))))
  (testing "initial-config rx-ring defaults on and is a v0_7 capability"
    (is (true? (:rx-ring model/initial-config)))
    (is (model/fw-supports? :v0_7 :rx-ring))
    (is (not (model/fw-supports? :legacy :rx-ring))))
  (testing "initial-config inband defaults off and is a v0_7 capability"
    (is (false? (:inband model/initial-config)))
    (is (model/fw-supports? :v0_7 :inband))
    (is (not (model/fw-supports? :legacy :inband))))
  (testing "initial-config clock-rate is valid key"
    (is (some? (get model/clock-rate-by-key (:clock-rate model/initial-config)))))
  (testing "initial-config socket chiptyp is valid"
    (is (some? (get model/chip-type-by-key (get-in model/initial-config [:socket-one :chiptype]))))))

(deftest fw-version-edges
  (testing "parse-fw-triple"
    (is (= [0 7 7]  (model/parse-fw-triple "0.7.7")))
    (is (= [0 10 0] (model/parse-fw-triple "v0.10.0-20261108")))
    (is (nil? (model/parse-fw-triple nil)))
    (is (nil? (model/parse-fw-triple "garbage"))))
  (testing "parse-fw-version keeps current values and splits 0.10.0 from 1.0.0"
    (is (= 70 (model/parse-fw-version "0.7.0")))
    (is (= 77 (model/parse-fw-version "0.7.7-BETA.20250101")))
    (is (= 80 (model/parse-fw-version "0.8.0")))
    (is (= 90 (model/parse-fw-version "0.9.0")))
    (is (= 0  (model/parse-fw-version nil)))
    (is (= 0  (model/parse-fw-version "garbage")))
    (is (< (model/parse-fw-version "0.9.9")
           (model/parse-fw-version "0.10.0")
           (model/parse-fw-version "1.0.0")))
    (is (not= (model/parse-fw-version "0.10.0") (model/parse-fw-version "1.0.0"))))
  (testing "fw-newer-than? is strict, fw-at-least? is not"
    (are [v newer atleast] (and (= newer   (model/fw-newer-than? v [0 8 0]))
                                (= atleast (model/fw-at-least?   v [0 8 0])))
      "0.7.7"  false false
      "0.8.0"  false true
      "0.9.0"  true  true
      "0.9.1"  true  true
      "0.10.0" true  true
      "1.0.0"  true  true
      "garbage" false false
      nil      false false)))

(deftest feature-bit-decode
  (testing "every bit maps to its key"
    (are [b k] (= #{k} (set (keep (fn [[kk v]] (when v kk)) (model/decode-features b))))
      0x01 :rp2350
      0x02 :usbnet
      0x04 :rgbvu
      0x08 :piouart
      0x10 :net
      0x20 :nsd
      0x40 :sidstream
      0x80 :emulator)
    (is (every? true?  (vals (model/decode-features 0xFF))))
    (is (nil? (model/decode-features nil)))))

(deftest supports-capabilities
  (let [c (fn [fw f] {:fw-version fw :features f})
        all-bits 0xFD]
    (testing "legacy and unknown versions support nothing"
      (doseq [k [:features-byte :midi-state :sysex :sid-patch-dump :ccmap
                 :clone :c64-app :net :usbnet :wifi :nsd :bt-nsd]]
        (is (false? (model/supports? (c "0.7.7" all-bits) k)) (str k))
        (is (false? (model/supports? (c nil all-bits) k)) (str k))
        (is (false? (model/supports? (c "garbage" all-bits) k)) (str k))
        (is (false? (model/supports? nil k)) (str k))))
    (testing "0.8.0 release: midi-state, sysex, feature bits"
      (is (true?  (model/supports? (c "0.8.0" 0) :midi-state)))
      (is (true?  (model/supports? (c "0.8.0" nil) :sysex)))
      (is (true?  (model/supports? (c "0.8.0" 0) :features-byte)))
      (is (false? (model/supports? (c "0.8.0" nil) :features-byte)))
      (is (false? (model/supports? (c "0.9.0" all-bits) :sid-patch-dump)))
      (is (false? (model/supports? (c "0.9.0" all-bits) :ccmap)))
      (is (false? (model/supports? (c "0.9.0" all-bits) :clone)))
      (is (false? (model/supports? (c "0.9.0" all-bits) :c64-app))))
    (testing "newer than 0.9.0"
      (doseq [fw ["0.9.1" "0.10.0" "1.0.0"]]
        (is (true? (model/supports? (c fw 0) :sid-patch-dump)) fw)
        (is (true? (model/supports? (c fw nil) :ccmap)) fw)
        (is (true? (model/supports? (c fw nil) :clone)) fw))
      (is (true?  (model/supports? (c "0.9.1" 0x80) :c64-app)))
      (is (false? (model/supports? (c "0.9.1" 0x7F) :c64-app)))
      (is (false? (model/supports? (c "0.9.1" nil) :c64-app))))
    (testing "net, wifi, nsd, bt-nsd follow their bits"
      (is (true?  (model/supports? (c "0.8.0" 0x10) :net)))
      (is (true?  (model/supports? (c "0.8.0" 0x10) :wifi)))
      (is (true?  (model/supports? (c "0.8.0" 0x10) :bt-nsd)))
      (is (false? (model/supports? (c "0.8.0" 0x10) :nsd)))
      (is (true?  (model/supports? (c "0.8.0" 0x20) :nsd)))
      (is (false? (model/supports? (c "0.8.0" 0x20) :wifi)))
      (is (false? (model/supports? (c "0.8.0" 0x20) :bt-nsd)))
      (is (false? (model/supports? (c "0.8.0" nil) :net))))
    (testing "USB network build: net and usbnet, no wifi or bt-nsd"
      (let [usb (c "0.9.2" 0x22)]
        (is (true?  (model/supports? usb :net)))
        (is (true?  (model/supports? usb :usbnet)))
        (is (true?  (model/supports? usb :nsd)))
        (is (false? (model/supports? usb :wifi)))
        (is (false? (model/supports? usb :bt-nsd))))
      (is (false? (model/supports? (c "0.9.2" 0x30) :usbnet)))
      (is (false? (model/supports? (c "0.9.0" 0x22) :usbnet)))
      (is (false? (model/supports? (c "0.9.0" 0x22) :net))))
    (testing "unknown key is unsupported"
      (is (false? (model/supports? (c "1.0.0" all-bits) :bogus))))))

(deftest midi-uart-gpios-per-pcb
  (is (= [14 15 17 26 27 28] (model/midi-uart-gpios "1.0")))
  (is (= [14 15 17 26 27 28] (model/midi-uart-gpios "1.2")))
  (is (= [14 17 26 27 28]    (model/midi-uart-gpios "1.3")))
  (is (= [17]                (model/midi-uart-gpios "1.4")))
  (is (= [17]                (model/midi-uart-gpios "1.5")))
  (is (= [17]                (model/midi-uart-gpios nil))))

(deftest midi-uart-clock-link-clash
  (is (true?  (model/midi-uart-blocked? {:clock-link true :midi-uart {:gpio 17}})))
  (is (false? (model/midi-uart-blocked? {:clock-link true :midi-uart {:gpio 14}})))
  (is (false? (model/midi-uart-blocked? {:clock-link false :midi-uart {:gpio 17}})))
  (is (true?  (model/clock-link-blocked? {:midi-uart {:enabled true :gpio 17}})))
  (is (false? (model/clock-link-blocked? {:midi-uart {:enabled true :gpio 14}})))
  (is (false? (model/clock-link-blocked? {:midi-uart {:enabled false :gpio 17}}))))
