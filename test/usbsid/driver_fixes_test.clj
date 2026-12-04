;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; driver_fixes_test.clj (Configtool)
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

(ns usbsid.driver-fixes-test
  "Config packet bytes, detect reply table, board action refusal without a board"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [usbsid.driver :as driver]
   [usbsid.net :as net]
   [usbsid.state :as state]))

(defn- ub [^bytes b] (mapv #(bit-and (long %) 0xff) b))

;;; Config packet

(deftest packet-holds-whole-ssid
  (let [p (ub (driver/config-packet (net/ssid-frame "MyNetwork")))]
    (is (= 12 (count p)))
    (is (= [0xD2 0x71 9] (subvec p 0 3)))
    (is (= "MyNetwork" (String. (byte-array (map unchecked-byte (subvec p 3))) "UTF-8")))))

(deftest packet-holds-longest-psk
  (let [psk (apply str (repeat net/psk-max "k"))
        p   (ub (driver/config-packet (net/psk-frame psk)))]
    (is (= 64 (count p)))
    (is (= [0xD2 0x72 61] (subvec p 0 3)))))

(deftest packet-refuses-over-64-bytes
  (is (thrown? clojure.lang.ExceptionInfo
               (driver/config-packet (into [0x72 62] (repeat 62 0x6B))))))

(deftest short-frame-padded-to-6-bytes
  (is (= [0xD2 0x74 1 0 0 0] (ub (driver/config-packet (net/wifi-enable-frame true)))))
  (is (= [0xD2 0x76 0x19 0xB5 0 0] (ub (driver/config-packet (net/port-frame 6581))))))

;;; Detect replies

(deftest detect-reply-table
  (testing "DETECT_SIDS replies on arg 0 only"
    (is (true? (driver/detect-replies? 0x51 0 :v0_7)))
    (is (true? (driver/detect-replies? 0x51 0 :legacy)))
    (is (false? (driver/detect-replies? 0x51 1 :v0_7))))
  (testing "DETECT_CLONES always replies"
    (is (true? (driver/detect-replies? 0x5A 0 :v0_7)))
    (is (true? (driver/detect-replies? 0x5A 0 :legacy))))
  (testing "AUTO_DETECT replies on v0.7+ unless save and reboot"
    (is (true? (driver/detect-replies? 0x5B 0 :v0_7)))
    (is (false? (driver/detect-replies? 0x5B 1 :v0_7)))
    (is (false? (driver/detect-replies? 0x5B 0 :legacy)))))

;;; Reset without board

(deftest reset-refused-without-board
  (let [calls (atom [])
        orig  @state/*state]
    (try
      (swap! state/*state assoc :log [])
      (with-redefs [driver/drv-atom               (atom nil)
                    driver/connected?             (fn [] false)
                    driver/jv-sendconfig          (fn [& a] (swap! calls conj [:send a]))
                    driver/reconnect-after-reboot! (fn [] (swap! calls conj [:reconnect]))]
        (is (false? @(driver/reset-mcu!))))
      (is (empty? @calls))
      (let [log (map str (:log @state/*state))]
        (is (some #(string/includes? % "Reset MCU refused") log))
        (is (not-any? #(string/includes? % "error") log)))
      (finally (reset! state/*state orig)))))
