;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; tone_test.clj (Configtool)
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

(ns usbsid.sid.tone-test
  "Test tone plan and SID options"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.tone :as tone]))

(deftest freq-reg-test
  (testing "440 Hz per clock"
    (is (= 7493 (tone/freq-reg 440 985248)))
    (is (= 7218 (tone/freq-reg 440 1022727)))
    (is (= 0xFFFF (tone/freq-reg 440 1))))
  (testing "unknown clock key falls back to PAL"
    (is (= 985248 (tone/clock-hz nil)))
    (is (= 985248 (tone/clock-hz :bogus)))
    (is (= 1022727 (tone/clock-hz :ntsc)))))

(deftest tone-plan-test
  (testing "pulse"
    (is (= {:enter []
            :body  [[:w 0x18 0x0F 6] [:w 0x05 0x00 6] [:w 0x06 0xF0 6]
                    [:w 0x00 0x45 6] [:w 0x01 0x1D 6]
                    [:w 0x02 0x00 6] [:w 0x03 0x08 6]
                    [:w 0x04 0x41 6] [:ms 1000]]
            :exit  [[:w 0x04 0x40 6] [:w 0x18 0x00 6] [:w 0x04 0x00 6]]}
           (tone/tone-plan :pulse :pal))))
  (testing "sawtooth, no pulse width"
    (is (= {:enter []
            :body  [[:w 0x18 0x0F 6] [:w 0x05 0x00 6] [:w 0x06 0xF0 6]
                    [:w 0x00 0x45 6] [:w 0x01 0x1D 6]
                    [:w 0x04 0x21 6] [:ms 1000]]
            :exit  [[:w 0x04 0x20 6] [:w 0x18 0x00 6] [:w 0x04 0x00 6]]}
           (tone/tone-plan :sawtooth :pal))))
  (testing "triangle"
    (let [p (tone/tone-plan :triangle :pal)]
      (is (= [:w 0x04 0x11 6] (nth (:body p) 5)))
      (is (= [[:w 0x04 0x10 6] [:w 0x18 0x00 6] [:w 0x04 0x00 6]] (:exit p)))))
  (testing "noise uses the fixed higher pitch"
    (let [reg (tone/freq-reg tone/noise-hz 985248)
          p   (tone/tone-plan :noise :pal)]
      (is (= 34057 reg))
      (is (= [:w 0x00 (bit-and reg 0xFF) 6] (nth (:body p) 3)))
      (is (= [:w 0x01 (bit-shift-right reg 8) 6] (nth (:body p) 4)))
      (is (= [:w 0x04 0x81 6] (nth (:body p) 5)))
      (is (= [[:w 0x04 0x80 6] [:w 0x18 0x00 6] [:w 0x04 0x00 6]] (:exit p)))))
  (testing "NTSC clock changes the pitch"
    (is (= [:w 0x00 0x32 6] (nth (:body (tone/tone-plan :sawtooth :ntsc)) 3))))
  (testing "every plan is valid"
    (doseq [{k :key} tone/waveforms]
      (is (nil? (bus/validate-plan (tone/tone-plan k :pal))))))
  (testing "unknown waveform throws"
    (is (thrown? clojure.lang.ExceptionInfo (tone/tone-plan :square :pal)))))

(deftest tone-plan-addresses-test
  (testing "writes map to the SID base"
    (let [items (bus/merge-writes (:body (tone/tone-plan :sawtooth :pal)) 0x40)]
      (is (= [0x58 0x45 0x46 0x40 0x41 0x44] (map first (second (first items)))))
      (is (= [:ms 1000] (second items))))))

(deftest sid-options-test
  (let [cfg {:socket-one {:enabled true :dualsid true
                          :sid1 {:addr 0x00} :sid2 {:addr 0x20}}
             :socket-two {:enabled true :dualsid false
                          :sid1 {:addr 0x40} :sid2 {:addr 0x60}}}]
    (testing "existing SIDs only"
      (is (= [{:key 1 :label "S1 SID 1 $00" :base 0x00}
              {:key 2 :label "S1 SID 2 $20" :base 0x20}
              {:key 3 :label "S2 SID 1 $40" :base 0x40}]
             (tone/sid-options cfg))))
    (testing "disabled socket"
      (is (= [1 2] (map :key (tone/sid-options (assoc-in cfg [:socket-two :enabled] false)))))))
  (testing "dual SID sockets list four SIDs"
    (let [cfg {:socket-one {:enabled true :dualsid true
                            :sid1 {:addr 0x00} :sid2 {:addr 0x20}}
               :socket-two {:enabled true :dualsid true
                            :sid1 {:addr 0x40} :sid2 {:addr 0x60}}}]
      (is (= ["S1 SID 1 $00" "S1 SID 2 $20"
              "S2 SID 1 $40" "S2 SID 2 $60"]
             (map :label (tone/sid-options cfg))))))
  (testing "no config lists all four"
    (is (= [1 2 3 4] (map :key (tone/sid-options nil))))
    (is (= [0x00 0x20 0x40 0x60] (map :base (tone/sid-options nil))))))

(deftest resolve-sid-test
  (let [opts (tone/sid-options nil)]
    (is (= 3 (:key (tone/resolve-sid opts 3))))
    (is (= 1 (:key (tone/resolve-sid opts nil))))
    (is (= 1 (:key (tone/resolve-sid opts 9))))
    (is (nil? (tone/resolve-sid [] 1)))))
