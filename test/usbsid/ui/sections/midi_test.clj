;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; midi_test.clj (Configtool)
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


(ns usbsid.ui.sections.midi-test
  "Reason line and popup decisions"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.events]
   [usbsid.ui.sections.midi :as m]))

(def ok-conn {:status :connected :fw-version "v0.9.1" :features 0xFF})
(def on-cfg  {:midi {:enabled true :emulator-app 0}})

(deftest reason-selection
  (testing "disconnected wins"
    (is (= :disconnected (m/midi-reason {:status :disconnected} on-cfg))))
  (testing "old firmware"
    (is (= :fw-too-old
           (m/midi-reason {:status :connected :fw-version "v0.7.0"} on-cfg)))
    (is (= :fw-too-old (m/midi-reason {:status :connected} on-cfg))))
  (testing "midi disabled in config"
    (is (= :midi-disabled
           (m/midi-reason ok-conn {:midi {:enabled false}}))))
  (testing "usable"
    (is (nil? (m/midi-reason ok-conn on-cfg))))
  (testing "text"
    (is (nil? (m/reason-text nil)))
    (is (re-find #"FEATURES" (m/reason-text :midi-disabled)))
    (is (every? string? (map m/reason-text [:disconnected :fw-too-old :midi-disabled])))))

(deftest popup-decision
  (is (true?  (m/popup-needed? 0 1 false)))
  (is (false? (m/popup-needed? 0 1 true)))
  (is (false? (m/popup-needed? 1 1 false)))
  (is (false? (m/popup-needed? 0 nil false))))

(deftest app-labels
  (is (= 0 (m/label->app "Cynthcart")))
  (is (= 1 (m/label->app "SID SYNTH")))
  (is (nil? (m/label->app "x"))))

(deftest section-builds
  (let [d (m/midi-section {:config on-cfg :connection ok-conn})]
    (is (= :v-box (:fx/type d)))
    (is (every? some? (:children d))))
  (let [d (m/midi-section {:config on-cfg :connection {:status :disconnected}})]
    (is (some #(some #{"c64-warning-text"} (flatten [(:style-class %)])) (:children d)))))
