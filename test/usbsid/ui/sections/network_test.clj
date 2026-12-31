;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; network_test.clj (Configtool)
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

(ns usbsid.ui.sections.network-test
  "NETWORK section pure helpers"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.ui.sections.network :as n]))

(def ok-conn  {:status :connected :fw-version "v0.9.1" :features 0x30})
(def wifi-conn {:status :connected :fw-version "v0.9.1" :features 0x10})
(def board {:ssid "home" :hostname "usbsid" :port 6581
            :wifi true :nsd true :bt-nsd false :discovery true})
(def ui-form (n/board->form board))

(deftest reason-selection
  (is (= :disconnected (n/net-reason {:status :disconnected})))
  (is (= :disconnected (n/net-reason {:status :disconnected :features 0x10 :fw-version "v0.9.1"})))
  (is (= :unsupported (n/net-reason {:status :connected :fw-version "v0.9.1" :features 0x00})))
  (is (= :unsupported (n/net-reason {:status :connected :fw-version "v0.7.0" :features 0x10})))
  (is (nil? (n/net-reason ok-conn)))
  (is (nil? (n/reason-text nil)))
  (is (every? string? (map n/reason-text [:disconnected :unsupported]))))

(deftest nav-visibility
  (is (true? (n/nav-visible? ok-conn)))
  (is (false? (n/nav-visible? {:status :disconnected})))
  (is (false? (n/nav-visible? {:status :connected :fw-version "v0.9.1" :features 0x00})))
  (let [items [{:key :midi} {:key :network} {:key :debug}]]
    (is (= items (n/visible-nav-items items ok-conn)))
    (is (= [{:key :midi} {:key :debug}] (n/visible-nav-items items {:status :disconnected})))
    (is (= [{:key :midi} {:key :debug}]
           (n/visible-nav-items items {:status :connected :fw-version "v0.9.1"})))))

(deftest board-form
  (is (= {:ssid "home" :hostname "usbsid" :port-text "6581"
          :wifi true :nsd true :discovery true}
         ui-form))
  (is (not-any? #{:psk} (keys ui-form))))

(deftest form-to-plan-wiring
  (testing "untouched form, no psk: nothing to do"
    (is (:empty? (n/apply-decision board ui-form ""))))
  (testing "changed ssid asks for a confirm"
    (let [d (n/apply-decision board (assoc ui-form :ssid "other") "")]
      (is (true? (:confirm? d)))
      (is (= ["SSID sent" "Network apply sent"] (:labels d)))))
  (testing "psk alone asks for a confirm"
    (is (true? (:confirm? (n/apply-decision board ui-form "secret1234")))))
  (testing "port change needs no confirm"
    (let [d (n/apply-decision board (assoc ui-form :port-text "7000") "")]
      (is (false? (:confirm? d)))
      (is (= ["NSD port sent" "Network apply sent"] (:labels d)))))
  (testing "wifi enable asks for a confirm"
    (is (true? (:confirm? (n/apply-decision board (assoc ui-form :wifi false) "")))))
  (testing "labels never hold values"
    (is (not-any? #(re-find #"secret1234|other" %)
                  (:labels (n/apply-decision board (assoc ui-form :ssid "other") "secret1234"))))))

(deftest form-errors-wiring
  (is (= #{:port} (set (keys (:errors (n/apply-decision board (assoc ui-form :port-text "abc") ""))))))
  (is (= #{:port} (set (keys (:errors (n/apply-decision board (assoc ui-form :port-text "70000") ""))))))
  (is (= #{:ssid} (set (keys (:errors (n/apply-decision board (assoc ui-form :ssid (apply str (repeat 33 "a"))) ""))))))
  (let [psk (apply str (repeat 62 "k"))
        e   (:errors (n/apply-decision board ui-form psk))]
    (is (= #{:psk} (set (keys e))))
    (is (not (re-find #"kkkk" (str e))))))

(deftest staged-form-psk
  (is (not (contains? (:form (n/staged->form ui-form "")) :psk)))
  (is (not (contains? (:form (n/staged->form ui-form nil)) :psk)))
  (is (= "abc" (:psk (:form (n/staged->form ui-form "abc"))))))

(deftest status-line
  (is (re-find #"READ" (n/status-text nil)))
  (is (= "Link: up | NSD session: active | RSSI: -60 dBm | IP: 10.0.0.5"
         (n/status-text {:status {:link-up true :session-active true :rssi -60}
                         :ip {:state :connected :ip "10.0.0.5"}})))
  (is (re-find #"RSSI: n/a" (n/status-text {:status {:link-up false} :ip {:state :down}}))))

(deftest section-description
  (testing "blocked shows the reason and no controls"
    (let [d (n/network-section {:connection {:status :disconnected}})]
      (is (= :v-box (:fx/type d)))
      (is (every? some? (:children d)))
      (is (= 3 (count (:children d))))))
  (testing "usable shows the PSK password field once, no show toggle"
    (let [d (n/network-section {:connection ok-conn :net board
                                :net-ui {:form ui-form :errors {}}})
          all (tree-seq coll? seq d)
          pw  (filter #(and (map? %) (= :password-field (:fx/type %))) all)]
      (is (= 1 (count pw)))
      (is (not (contains? (first pw) :text)))
      (is (some #(and (map? %) (= "READ" (:text %))) all))))
  (testing "wifi only board hides the NSD block"
    (let [all (tree-seq coll? seq (n/network-section {:connection wifi-conn :net board
                                                      :net-ui {:form ui-form}}))]
      (is (not-any? #(and (map? %) (= "NSD" (:text %))) all))
      (is (some #(and (map? %) (= "BLUETOOTH" (:text %))) all)))))

(def usb-conn {:status :connected :fw-version "v0.9.2" :features 0x22})
(def usb-board {:hostname "usbsid" :port 6581 :nsd true :discovery true
                :wifi false :bt-nsd false :usbnet true :usbnet-build true
                :usbnet-ip-mode 2 :static-ip "" :netmask "" :gateway ""})
(def usb-form (n/board->form usb-board))

(defn- nodes
  "All maps of a section description."
  [connection board form]
  (filter map? (tree-seq coll? seq (n/network-section
                                    {:connection connection :net board
                                     :net-ui {:form form :errors {}}}))))

(defn- texts [ns*]
  (set (keep :text ns*)))

(defn- field
  "Text field of form key `k`."
  [ns* k]
  (first (filter #(= {:event/type :net-edit :key k} (:on-text-changed %)) ns*)))

(deftest usbnet-board-form
  (is (= {:hostname "usbsid" :port-text "6581" :nsd true :discovery true
          :usbnet-ip-mode 2 :static-ip "" :netmask "" :gateway ""}
         usb-form))
  (is (= (-> usb-form (dissoc :port-text) (assoc :port 6581))
         (:form (n/staged->form usb-form "")))
      "staged form keeps address keys")
  (is (:empty? (n/apply-decision usb-board usb-form ""))))

(deftest usbnet-section-blocks
  (let [all (nodes usb-conn usb-board usb-form)
        t   (texts all)]
    (is (every? t ["USB NETWORK" "NSD" "Hostname" "Static IP address"]))
    (is (not-any? t ["WIFI" "BLUETOOTH" "PSK (WiFi password)" "Signal (RSSI)"]))
    (is (not-any? #(re-find #"WiFi|Bluetooth" %) t))
    (is (not-any? #(= :password-field (:fx/type %)) all))
    (is (every? t n/usbnet-warnings)))
  (testing "wifi boards show no USB network block"
    (let [t (texts (nodes ok-conn board ui-form))]
      (is (t "WIFI"))
      (is (not (t "USB NETWORK"))))))

(deftest usbnet-static-fields
  (doseq [[mode off?] [[2 true] [0 true] [1 false]]
          k           [:static-ip :netmask :gateway]]
    (is (= off? (:disable (field (nodes usb-conn usb-board
                                        (assoc usb-form :usbnet-ip-mode mode))
                                 k)))
        (str mode " " k))))

(deftest usbnet-decisions
  (let [static (assoc usb-form :usbnet-ip-mode 1 :static-ip "192.168.7.2"
                      :netmask "255.255.255.0")
        d      (n/apply-decision usb-board static "")]
    (is (true? (:confirm? d)))
    (is (= n/address-confirm-text (:confirm-text d))))
  (is (= #{:static-ip :netmask}
         (set (keys (:errors (n/apply-decision usb-board (assoc usb-form :usbnet-ip-mode 1) ""))))))
  (is (true? (n/usbnet-toggle-change? usb-board false)))
  (is (false? (n/usbnet-toggle-change? usb-board true)))
  (is (false? (n/usbnet-toggle-change? nil true))))
