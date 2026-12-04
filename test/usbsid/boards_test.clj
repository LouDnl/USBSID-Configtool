;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; boards_test.clj (Configtool)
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

(ns usbsid.boards-test
  "Board selection rules and board enumeration with every Java call
  redefined"
  (:require
   [clojure.test :refer [are deftest is testing]]
   [usbsid.boards :as boards]
   [usbsid.driver :as driver]
   [usbsid.state :as state])
  (:import
   [org.usb4java LibUsb]
   [usbsid USBSIDDevice$DeviceInfo]))

;;; Helpers

(def serial-a "E660C0D1C7000A1A")
(def serial-b "E660C0D1C7000B2B")
(def serial-c "E660C0D1C7000C3C")

(defn- board
  [serial & {:keys [product bus port]
             :or   {product "USBSID-Pico2 v1.5" bus 1 port "2"}}]
  {:serial serial :product product :bus bus :port port})

(def a (board serial-a))
(def b (board serial-b :product "USBSID-Pico v1.3" :port "1.4"))
(def c (board serial-c :product "USBSID-Pico_W v1.0" :bus 3))
(def unreadable (board "" :product "" :port "3"))

(defn- info
  "Build a real DeviceInfo, port path `ports` as a vector."
  [serial product bus ports index]
  (USBSIDDevice$DeviceInfo. serial product (int bus)
                            (mapv int ports) (int index)))

(defn- listed
  "Run list-boards on `infos` with every Java call redefined. Return all boards
  and recorded calls."
  [windows? infos]
  (let [calls (atom [])]
    (with-redefs [driver/jv-windows?  (fn [] windows?)
                  driver/jv-setdriver (fn [d] (swap! calls conj [:driver d]))
                  driver/jv-enumerate (fn [] (swap! calls conj [:enumerate]) infos)]
      {:boards (driver/list-boards) :calls @calls})))

;;; Labels

(deftest pcb-version-from-product
  (is (= "1.5" (boards/pcb-version "USBSID-Pico2_W v1.5")))
  (is (= "1.0" (boards/pcb-version "USBSID-Pico v1.0")))
  (is (= "1.3" (boards/pcb-version "USBSID-Pico v1.3 ")))
  (is (nil? (boards/pcb-version "USBSID-Pico")))
  (is (nil? (boards/pcb-version "")))
  (is (nil? (boards/pcb-version nil))))

(deftest labels
  (testing "serial and PCB version"
    (is (= (str serial-a " - v1.5") (boards/board-label a)))
    (is (= "...C7000A1A - v1.5" (boards/short-board-label a))))
  (testing "no PCB version: location in its place"
    (let [old (assoc b :product "USBSID-Pico")]
      (is (= (str serial-b " @ port 1-1.4") (boards/board-label old)))
      (is (= "...C7000B2B @ port 1-1.4" (boards/short-board-label old)))))
  (testing "no PCB version and no location"
    (let [bare {:serial serial-a :product "" :bus 0 :port ""}]
      (is (= serial-a (boards/board-label bare)))))
  (testing "unreadable serial"
    (is (= "<no serial> @ port 1-3" (boards/board-label unreadable)))
    (is (= "<no serial> @ port 1-3" (boards/short-board-label unreadable)))
    (is (= "<no serial> @ port 1-3 - v1.5"
           (boards/board-label (assoc a :serial "" :port "3"))))
    (is (= "<no serial>"
           (boards/board-label {:serial "" :product "" :bus 0 :port ""}))))
  (testing "short serial kept whole"
    (is (= "ABC - v1.5" (boards/short-board-label (board "ABC"))))))

;;; Identity and selection

(deftest identity-rules
  (is (boards/same-board? a a))
  (testing "case insensitive"
    (is (boards/same-board? a {:serial "e660c0d1c7000a1a"})))
  (testing "replug on another port"
    (is (boards/same-board? a (assoc a :bus 4 :port "1.2.3"))))
  (is (not (boards/same-board? a b)))
  (testing "unreadable serial matches nothing"
    (is (not (boards/same-board? unreadable unreadable)))
    (is (not (boards/same-board? a unreadable)))
    (is (not (boards/same-board? {:serial nil} {:serial nil})))
    (is (not (boards/same-board? a nil))))
  (is (boards/selectable? a))
  (is (not (boards/selectable? unreadable))))

(deftest picker-visibility
  (is (not (boards/picker-visible? [])))
  (is (not (boards/picker-visible? [a])))
  (is (boards/picker-visible? [a b]))
  (is (boards/picker-visible? [a b c]))
  (is (boards/picker-visible? [a unreadable])))

(def d (board "E660C0D1C7000D4D" :port "5"))

(deftest refreshed-selection-rules
  (testing "no picker: no selection"
    (is (nil? (boards/refreshed-selection [] serial-a)))
    (is (nil? (boards/refreshed-selection [a] serial-a)))
    (is (nil? (boards/refreshed-selection [b] serial-a)))
    (is (nil? (boards/refreshed-selection [unreadable] nil))))
  (testing "selection kept while detected"
    (is (= serial-b (boards/refreshed-selection [a b] serial-b)))
    (is (= serial-c (boards/refreshed-selection [a b c d] serial-c)))
    (is (= serial-a (boards/refreshed-selection [b a] "e660c0d1c7000a1a"))))
  (testing "selection gone: nil, no other board"
    (is (nil? (boards/refreshed-selection [a b] serial-c)))
    (is (nil? (boards/refreshed-selection [a b d unreadable] serial-c))))
  (testing "no selection: nothing preselected"
    (is (nil? (boards/refreshed-selection [a b c d] nil)))
    (is (nil? (boards/refreshed-selection [a unreadable] ""))))
  (testing "selected board on another port"
    (let [moved (assoc a :bus 2 :port "4")]
      (is (= serial-a (boards/refreshed-selection [b moved] serial-a))))))

(deftest connect-plan-rules
  (testing "no picker: first board"
    (is (= {:target ""} (boards/connect-plan [] nil)))
    (is (= {:target ""} (boards/connect-plan [b] serial-a))))
  (testing "four boards without selection: refuse, no target"
    (is (= {:refuse "Choose a board before CONNECT"}
           (boards/connect-plan [a b c d] nil)))
    (is (= {:refuse "Choose a board before CONNECT"}
           (boards/connect-plan [a b c d] ""))))
  (testing "selected board opens"
    (is (= {:target serial-c} (boards/connect-plan [a b c d] serial-c))))
  (testing "selected board gone: refuse"
    (is (= {:refuse (str "Board " serial-c " not found, choose a board")}
           (boards/connect-plan [a b d] serial-c))))
  (testing "choice message follows plan"
    (is (= "Choose a board before CONNECT"
           (boards/choice-message [a b c d] nil)))
    (is (nil? (boards/choice-message [a b c d] serial-a)))
    (is (nil? (boards/choice-message [a] nil)))))

(deftest reconnect-rules
  (testing "remembered present, any board count"
    (is (= a (boards/reconnect-target [a] serial-a)))
    (is (= b (boards/reconnect-target [a b] serial-b)))
    (is (= c (boards/reconnect-target [a b c] serial-c)))
    (is (= c (boards/reconnect-target [a b c d] serial-c))))
  (testing "remembered absent: never another board"
    (is (nil? (boards/reconnect-target [] serial-a)))
    (is (nil? (boards/reconnect-target [b] serial-a)))
    (is (nil? (boards/reconnect-target [b c] serial-a)))
    (is (nil? (boards/reconnect-target [unreadable] serial-a))))
  (testing "nothing remembered"
    (is (nil? (boards/reconnect-target [a] nil)))
    (is (nil? (boards/reconnect-target [unreadable] ""))))
  (testing "replug on another port, other case"
    (let [moved (assoc a :bus 2 :port "4")]
      (is (= moved (boards/reconnect-target [b moved]
                                            "e660c0d1c7000a1a"))))))

;;; Enumeration

(deftest list-boards-none
  (is (= [] (:boards (listed false [])))))

(deftest list-boards-maps
  (let [one (:boards (listed false [(info serial-a "USBSID-Pico2 v1.5" 1 [2] 0)]))]
    (is (= [{:serial      serial-a
             :product     "USBSID-Pico2 v1.5"
             :bus         1
             :port        "2"
             :index       0
             :label       (str serial-a " - v1.5")
             :short-label "...C7000A1A - v1.5"}]
           one))
    (is (not (boards/picker-visible? one)))))

(deftest list-boards-several
  (let [three (:boards (listed false
                               [(info serial-a "USBSID-Pico2 v1.5" 1 [2] 0)
                                (info serial-b "USBSID-Pico v1.3" 1 [4 1] 1)
                                (info "" "" 3 [] 2)]))]
    (is (= [serial-a serial-b ""] (mapv :serial three)))
    (is (= ["2" "4.1" ""] (mapv :port three)))
    (is (= [0 1 2] (mapv :index three)))
    (is (= "<no serial>" (:label (peek three))))
    (is (boards/picker-visible? three))
    (is (= serial-b (boards/refreshed-selection three serial-b)))
    (is (nil? (boards/refreshed-selection three nil)))))

(deftest list-boards-replug
  (let [before (:boards (listed false [(info serial-a "USBSID-Pico v1.3" 1 [2] 0)]))
        after  (:boards (listed false [(info serial-a "USBSID-Pico v1.3" 5 [1 3] 0)]))]
    (is (boards/same-board? (first before) (first after)))
    (is (= [5 "1.3"] ((juxt :bus :port) (first after))))
    (is (= (first after) (boards/reconnect-target after serial-a)))))

(deftest list-boards-backend
  (testing "Windows selects the connect backend before listing"
    (is (= [[:driver "libusb-winusb"] [:enumerate]]
           (:calls (listed true [])))))
  (testing "other platforms keep the driver default"
    (is (= [[:enumerate]] (:calls (listed false []))))))

(deftest backend-name
  (with-redefs [driver/jv-windows? (fn [] true)]
    (is (= "libusb-winusb" (#'driver/usb-backend))))
  (with-redefs [driver/jv-windows? (fn [] false)]
    (is (= "usbx" (#'driver/usb-backend)))))

(deftest opened-serial-log
  (let [orig @state/*state]
    (try
      (doseq [[serial line] [[serial-a (str "Opened board serial: " serial-a)]
                             ["" "Opened board serial: unreadable"]]]
        (swap! state/*state assoc :log [])
        (with-redefs [driver/jv-getserial (fn [] serial)]
          (#'driver/log-opened-serial!))
        (is (some #(.contains (str %) ^String line) (:log @state/*state))))
      (finally (reset! state/*state orig)))))

(deftest open-failure-texts
  (are [code text] (= (str "Connection failed - " text) (driver/open-failure-text code))
    LibUsb/ERROR_BUSY      "board in use by another program"
    LibUsb/ERROR_ACCESS    "no access to board, check permissions or other programs"
    LibUsb/ERROR_NO_DEVICE "device not found"
    0                      "device not found"))
