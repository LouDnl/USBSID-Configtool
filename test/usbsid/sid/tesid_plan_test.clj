;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; tesid_plan_test.clj (Configtool)
;; This file is part of USBSID-Configtool (https://github.com/LouDnl/USBSID-Configtool)
;; File author: Thomas Jansson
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

(ns usbsid.sid.tesid-plan-test
  "TESID write plan and guard"
  (:require
   [clojure.test :refer [deftest is]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.tesid-plan :as plan]))

(deftest write-plan-shape
  (let [p (plan/write-plan plan/defaults)]
    (is (nil? (bus/validate-plan p)))
    (is (empty? (:enter p)))
    (is (empty? (:exit p)))
    (is (= [[:w 0x1C 0xE0 30] [:w 0x1F 0x54 30] [:w 0x1E 0x51 30] [:w 0x1D 0xC0 30]]
           (:body p)))))

(deftest write-plan-values
  (let [p (plan/write-plan (assoc plan/defaults :filter 1 :alt-triangle 1 :alt-noise 1))]
    (is (= [0xE1 0x54 0x51 0xC9] (mapv #(nth % 2) (:body p)))))
  (is (= 0x0F (plan/waveform-bits {:alt-triangle 1 :alt-saw 1 :alt-pulse 1 :alt-noise 1})))
  (is (= 0x00 (plan/waveform-bits plan/defaults))))

(deftest guard
  (is (nil? (plan/check-plan (plan/write-plan plan/defaults))))
  (is (nil? (plan/check-plan {:body [[:w 0x1C 0xE1 30]]})))
  (is (re-find #"outside the whitelist" (plan/check-plan {:body [[:w 0x1C 0xE2 30]]})))
  (is (re-find #"outside the whitelist" (plan/check-plan {:body [[:w 0x1F 0x44 30]]})))
  (is (re-find #"outside the whitelist"
               (plan/check-plan {:body [[:w 0x1E 0x51 30] [:w 0x1F 0x54 30] [:w 0x1D 0xC0 30]]})))
  (is (re-find #"not complete" (plan/check-plan {:body [[:w 0x1F 0x54 30] [:w 0x1E 0x51 30]]})))
  (is (re-find #"no reads" (plan/check-plan {:body [[:r 0x1D 6]]})))
  (is (re-find #"no exit block" (plan/check-plan {:exit [[:w 0x1C 0xE0 30]]}))))
