;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; net_apply_test.clj (Configtool)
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

(ns usbsid.net-apply-test
  "Full network apply cycle on a fake transport: the PSK stays in its frame"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.ini-io :as ini-io]
   [usbsid.net :as net]
   [usbsid.state :as state]
   [usbsid.ui.dialogs :as dialogs]))

(def test-psk "Zq7-test-PSK-9183")

(def sent (atom []))

(defn- reply
  "64 byte READ_NETCFG reply for ssid with flags."
  [ssid flags]
  (let [b (byte-array 64)]
    (aset b 0 (unchecked-byte 0x7A))
    (aset b 1 (unchecked-byte 0x7F))
    (doseq [[i c] (map-indexed vector (.getBytes ^String ssid "UTF-8"))]
      (aset b (+ 2 i) (unchecked-byte c)))
    (aset b 59 (unchecked-byte (bit-and 6581 0xff)))
    (aset b 60 (unchecked-byte (bit-shift-right 6581 8)))
    (aset b 61 (unchecked-byte flags))
    (aset b 62 (unchecked-byte 0x8F))
    (aset b 63 (unchecked-byte 0xFF))
    b))

(defn- fake-read [cmd]
  (case (long cmd)
    0x7A (reply "home" 0x03)
    0x70 (doto (byte-array 64) (aset 0 (byte 1)) (aset 1 (byte 0)) (aset 2 (byte 1)) (aset 3 (unchecked-byte -55)))
    0x7B (doto (byte-array 64) (aset 0 (byte 3)) (aset 1 (byte 10)) (aset 4 (byte 7)))
    (byte-array 64)))

(defn- with-fake [f]
  (let [saved @state/*state]
    (reset! sent [])
    (swap! state/*state assoc :connection
           {:status :connected :fw-version "v0.9.1" :features 0x10})
    (try
      (with-redefs [driver/connected?  (fn [] true)
                    driver/send-frame! (fn [frame] (swap! sent conj (vec frame)))
                    driver/read-raw    fake-read]
        (f))
      (finally (reset! state/*state saved)))))

(use-fixtures :each with-fake)

(defn- psk-bytes [] (vec (.getBytes ^String test-psk "UTF-8")))

(defn- contains-run?
  "True when vector v holds the sub-vector run."
  [v run]
  (boolean (some #(= run (subvec v % (+ % (count run))))
                 (range 0 (inc (- (count v) (count run)))))))

(defn- leaks?
  [s]
  (string/includes? s test-psk))

(defn- no-leak-everywhere []
  (is (not (leaks? (str @state/*state))) "state")
  (is (not (leaks? (string/join "\n" (:log @state/*state)))) "log")
  (is (not (leaks? (ini-io/config->ini (:config @state/*state) "v0.9.1" (:net @state/*state)))) "ini"))

(deftest psk-only-in-psk-frame
  (is (map? @(driver/read-net!)))
  (let [form {:ssid "other" :psk test-psk :hostname "usbsid"
              :wifi true :nsd true :discovery true :port 6581}]
    (is (true? @(driver/apply-net! form)))
    (let [frames  @sent
          holders (filter #(contains-run? % (psk-bytes)) frames)]
      (testing "frame order, one frame per changed field, apply last"
        (is (= [0x71 0x72 0x73 0x7C 0x77] (mapv first frames))))
      (testing "psk bytes only in the psk frame"
        (is (= [(net/psk-frame test-psk)] (vec holders)))
        (is (= 0x72 (ffirst holders))))
      (testing "other frames hold no psk bytes"
        (is (not-any? #(contains-run? % (psk-bytes))
                      (remove #(= 0x72 (first %)) frames))))))
  (testing "state, log and ini never hold the psk"
    (no-leak-everywhere)
    (is (string/includes? (str (:log @state/*state)) "PSK sent"))))

(deftest empty-psk-sends-no-psk-frame
  (is (map? @(driver/read-net!)))
  (is (true? @(driver/apply-net! {:ssid "other" :psk ""})))
  (is (not-any? #(= 0x72 (first %)) @sent)))

(deftest invalid-psk-refused-without-leak
  (is (map? @(driver/read-net!)))
  (let [long-psk (str test-psk (apply str (repeat 62 "x")))]
    (is (false? @(driver/apply-net! {:psk long-psk})))
    (is (empty? @sent))
    (is (not (string/includes? (str @state/*state) long-psk)))
    (is (not (string/includes? (string/join "\n" (:log @state/*state)) long-psk)))))

(deftest unsupported-board-sends-nothing
  (swap! state/*state assoc :connection {:status :connected :fw-version "v0.9.1" :features 0x00})
  (is (false? @(driver/apply-net! {:ssid "x" :psk test-psk})))
  (is (empty? @sent))
  (no-leak-everywhere))

(deftest reads-without-reply
  (with-redefs [driver/read-raw (fn [_] nil)]
    (testing "a network read gives nil"
      (is (nil? @(driver/read-net!)))
      (is (nil? (:net @state/*state))))
    (testing "apply without a board config sends nothing"
      (is (false? @(driver/apply-net! {:ssid "other" :psk test-psk})))
      (is (empty? @sent))
      (is (string/includes? (str (:log @state/*state)) "network config not read"))))
  (no-leak-everywhere))

(deftest wifi-off-apply-sends-credentials
  (with-redefs [driver/read-raw (fn [cmd]
                                  (if (= 0x7A (long cmd)) (reply "" 0x02) (fake-read cmd)))]
    (is (map? @(driver/read-net!)))
    (is (false? (:wifi (:net @state/*state))))
    (is (true? @(driver/apply-net! {:ssid "home" :psk test-psk :hostname "box"
                                    :wifi false :nsd true :discovery false :port 6581})))
    (let [frames @sent]
      (testing "SSID, PSK and hostname go out, WIFI_APPLY last, no WiFi enable"
        (is (= [0x71 0x72 0x73 0x77] (mapv first frames))))
      (testing "whole values in their frames"
        (is (= (net/ssid-frame "home") (first frames)))
        (is (= (net/psk-frame test-psk) (second frames)))
        (is (= (net/hostname-frame "box") (nth frames 2))))))
  (no-leak-everywhere))

(defn- wait-net-idle []
  (loop [i 0]
    (when (and (< i 300) (get-in @state/*state [:net-ui :busy]))
      (Thread/sleep 10)
      (recur (inc i)))))

(deftest ini-network-export-and-import
  (testing "export reads the network config when absent"
    (swap! state/*state dissoc :net :net-ui)
    (let [file (java.io.File/createTempFile "usbsid" ".ini")]
      (try
        @(events/export-ini! file @state/*state)
        (is (= "home" (:ssid (ini-io/ini->network (slurp file)))))
        (finally (.delete file)))))
  (testing "import fills the form and sends nothing"
    (swap! state/*state dissoc :net :net-ui)
    (events/import-network! {:ssid "other" :nsd false})
    (wait-net-idle)
    (let [form (get-in @state/*state [:net-ui :form])]
      (is (= ["other" false] ((juxt :ssid :nsd) form)))
      (is (string? (:port-text form))))
    (is (empty? @sent))))

(deftest loaded-ini-asks-before-writing
  (let [old    @state/*state
        titles (atom [])
        writes (atom 0)
        ask    (fn [connection accept?]
                 (reset! titles [])
                 (reset! writes 0)
                 (swap! state/*state assoc :connection connection)
                 (with-redefs [dialogs/confirm!     (fn [title _ on-ok]
                                                      (swap! titles conj title)
                                                      (when accept? (on-ok)))
                               driver/write-config! (fn [] (swap! writes inc))]
                   (events/offer-ini-write!))
                 [(count @titles) @writes])]
    (try
      (testing "a write follows OK only"
        (is (= [1 1] (ask {:status :connected :fw-line :v0_7} true)))
        (is (= [1 0] (ask {:status :connected :fw-line :v0_7} false))))
      (testing "no question without a board or with older or unknown firmware"
        (is (= [0 0] (ask {:status :disconnected :fw-line :v0_7} true)))
        (is (= [0 0] (ask {:status :connected :fw-line :legacy} true)))
        (is (= [0 0] (ask {:status :connected :fw-line :unknown} true))))
      (testing "the question warns about socket voltage"
        (is (string/includes? events/ini-write-text "voltage")))
      (finally (reset! state/*state old)))))

(defn- usb-reply
  "Fake reads of a USB network build, switch on."
  [cmd]
  (case (long cmd)
    0x7A (reply "" 0x6A)
    0x7F (byte-array (map unchecked-byte (concat [2] (repeat 12 0))))
    (fake-read cmd)))

(defn- usb-connection! []
  (swap! state/*state assoc :connection
         {:status :connected :fw-version "v0.9.2" :features 0x22}))

(deftest usbnet-apply-sends-no-wifi-frames
  (usb-connection!)
  (with-redefs [driver/read-raw usb-reply]
    (is (true? (:usbnet-build @(driver/read-net!))))
    (is (true? @(driver/apply-net! {:ssid "home" :psk test-psk :wifi true
                                    :hostname "box" :usbnet-ip-mode 1
                                    :static-ip "192.168.7.2"
                                    :netmask "255.255.255.0" :gateway ""})))
    (is (= [0x73 0x7D 0x7E 0x77] (mapv first @sent))))
  (no-leak-everywhere))

(deftest usbnet-ini
  (usb-connection!)
  (with-redefs [driver/read-raw usb-reply]
    (testing "export has no WiFi keys"
      (swap! state/*state dissoc :net :net-ui)
      (let [ini (ini-io/config->ini (:config @state/*state) "v0.9.2" @(driver/read-net!))
            values (ini-io/ini->network ini)]
        (is (= #{:hostname :port-text :nsd :discovery} (set (keys values))))))
    (testing "import skips WiFi values and sends nothing"
      (swap! state/*state dissoc :net :net-ui)
      (events/import-network! {:ssid "other" :wifi true :nsd false})
      (wait-net-idle)
      (let [form (get-in @state/*state [:net-ui :form])]
        (is (not (contains? form :ssid)))
        (is (not (contains? form :wifi)))
        (is (false? (:nsd form))))
      (is (empty? @sent)))))

(deftest usbnet-switch
  (usb-connection!)
  (let [waits (atom 0)]
    (with-redefs [driver/read-raw usb-reply
                  driver/reconnect-after-reboot! (fn [] (swap! waits inc))]
      (testing "unchanged value sends nothing"
        (is (false? @(driver/set-usbnet! true)))
        (is (empty? @sent)))
      (testing "changed value sends one frame and waits for board"
        (is (true? @(driver/set-usbnet! false)))
        (is (= [[0x8B 0]] @sent))
        (is (= 1 @waits))))))

(deftest usbnet-switch-refused-on-wifi-build
  (is (false? @(driver/set-usbnet! true)))
  (is (empty? @sent)))
