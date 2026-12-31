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
   [usbsid.state :as state]
   [usbsid.ui.sections.features :as features]))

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
;;; Board actions without board

(def ^:private offline-actions
  "Label, call and expected result of each guarded action."
  [["Read config"          driver/read-config!                   false]
   ["Set config"           #(driver/set-config! [:clock-rate] :ntsc) false]
   ["Write config"         driver/write-config!                  false]
   ["Save config"          driver/save-config!                   false]
   ["Save+reboot"          driver/save-reboot!                   false]
   ["Reset config"         driver/reset-config!                  false]
   ["Apply config"         driver/apply-config!                  false]
   ["Reload config"        driver/reload-config!                 false]
   ["Confirm config"       driver/confirm-config!                false]
   ["Auto detect"          driver/auto-detect!                   false]
   ["Detect SIDs"          driver/detect-sids!                   false]
   ["Detect clones"        driver/detect-clones!                 false]
   ["Test all SIDs"        driver/test-all-sids!                 false]
   ["Test SID 2"           #(driver/test-sid! 2)                 false]
   ["Stop tests"           driver/stop-tests!                    false]
   ["Restart bus"          driver/restart-bus!                   false]
   ["Restart clock"        driver/restart-clk!                   false]
   ["Sync PIOs"            driver/sync-pios!                     false]
   ["Reset SIDs"           driver/reset-sids!                    false]
   ["Reset SID registers"  driver/reset-sid-registers!           false]
   ["Toggle audio switch"  driver/toggle-audio!                  false]
   ["Mute SIDs"            #(driver/mute-sids! true)             false]
   ["Unmute SIDs"          #(driver/mute-sids! false)            false]
   ["Hotflip sockets"      driver/hotflip-sockets!               false]
   ["Clock link"           #(driver/set-clock-link! true)        false]
   ["MIDI UART in"         #(driver/set-midi-uart! true 17)      false]
   ["Load MIDI state"      driver/midi-load-state!               false]
   ["Save MIDI state"      driver/midi-save-state!               false]
   ["Reset MIDI state"     driver/midi-reset-state!              false]
   ["Start C64 MIDI app"   driver/c64-midiapp-start!             false]
   ["Stop C64 MIDI app"    driver/c64-midiapp-stop!              false]
   ["Restart C64 MIDI app" driver/c64-midiapp-restart!           false]
   ["Read network"         driver/read-net!                      false]
   ["Apply network"        #(driver/apply-net! {:wifi true})     false]
   ["Forget network"       driver/forget-net!                    false]
   ["Bluetooth NSD"        #(driver/set-bt-nsd! true)            false]
   ["Reset MCU"            driver/reset-mcu!                     false]
   ["Bootloader"           driver/bootloader!                    false]
   ["Apply preset"         #(driver/apply-preset! :quad)         false]])

(defn- offline-run
  "Call `(f)` with no board open, every board call recorded. Return
  `[result calls log]`, a future result dereferenced."
  [f]
  (let [calls (atom [])
        rec   (fn [k] (fn [& a] (swap! calls conj (into [k] a)) nil))
        orig  @state/*state]
    (try
      (swap! state/*state assoc :log []
             :connection {:status :disconnected :fw-line :v0_7 :fw-version "0.9.1"
                          :features 0x00})
      (with-redefs [driver/drv-atom                (atom nil)
                    driver/connected?              (fn [] false)
                    driver/set-cfg                 (rec :set-cfg)
                    driver/jv-sendconfig           (rec :send)
                    driver/jv-sendconfig-arg       (rec :send-arg)
                    driver/jv-sync-write           (rec :sync-write)
                    driver/jv-detect-read          (rec :detect)
                    driver/jv-bootloader           (rec :bootloader)
                    driver/jv-set-sidtype          (rec :set-sidtype)
                    driver/jv-sync                 (rec :clone-sync)
                    driver/jv-async-write          (rec :async-write)
                    driver/read-raw                (rec :read-raw)
                    driver/do-read-config          (rec :read-config)
                    driver/reconnect-after-reboot! (rec :reconnect)]
        (let [r (f)
              r (if (future? r) (deref r 5000 ::timeout) r)]
          [r @calls (mapv str (:log @state/*state))]))
      (finally (reset! state/*state orig)))))

(defn- refused-cleanly?
  [label calls log]
  (and (empty? calls)
       (some #{(str label " refused: no board connected")} log)
       (not-any? #(string/includes? % "error") log)))

(deftest board-actions-refused-without-board
  (doseq [[label f expected] offline-actions]
    (testing label
      (let [[r calls log] (offline-run f)]
        (is (= expected r))
        (is (refused-cleanly? label calls log) (pr-str [calls log]))))))

(deftest send-config-refused-without-board
  (let [[r calls log] (offline-run #(driver/send-config! {:clock-rate :ntsc}))]
    (is (false? r))
    (is (refused-cleanly? "Send config" calls log) (pr-str [calls log]))))

(deftest write-config-keeps-status-without-board
  (let [orig @state/*state]
    (try
      (swap! state/*state assoc-in [:connection :config-status] :loaded)
      (with-redefs [driver/connected? (fn [] false)]
        @(driver/write-config!))
      (is (= :loaded (get-in @state/*state [:connection :config-status])))
      (finally (reset! state/*state orig)))))

(deftest clone-actions-refused-without-board
  (testing "clone-set-sidtype! keeps a result map"
    (let [[r calls log] (offline-run #(driver/clone-set-sidtype! 1 1 3 0))]
      (is (= {:ok false :status nil :error :no-board :message "No board connected"} r))
      (is (refused-cleanly? "Clone set SID type" calls log) (pr-str [calls log]))))
  (testing "clone-sync! keeps a result map"
    (let [[r calls log] (offline-run #(driver/clone-sync! 0))]
      (is (= :no-board (:error r)))
      (is (false? (:ok r)))
      (is (nil? (:status r)))
      (is (refused-cleanly? "Clone sync" calls log) (pr-str [calls log]))))
  (testing "run-clone-plan! gives a gate refusal"
    (let [[r calls log] (offline-run #(driver/run-clone-plan! :fpgasid 1 1 [] {}))]
      (is (= :no-board (:error r)))
      (is (= :gate (:stage r)))
      (is (= "No board connected" (:message r)))
      (is (refused-cleanly? "Clone plan" calls log) (pr-str [calls log])))))

;;; Audio switch toggle and hotflip

(defn- read-back-run
  "Run driver call `f` on a connected board with `config`, the board replies
  with config map `reply`, nil for no reply. Return sent commands, config,
  dirty flag and log."
  [f config reply]
  (let [sent (atom [])
        orig @state/*state]
    (try
      (swap! state/*state assoc :log [] :config config :dirty false
             :connection {:status :connected :fw-line :v0_7 :fw-version "0.9.1"})
      (with-redefs [driver/connected?             (fn [] true)
                    driver/jv-sendconfig          (fn [cmd] (swap! sent conj cmd))
                    driver/do-read-config         (fn [_] reply)
                    driver/valid-config-response? some?
                    driver/parse-config-bytes     (fn [_ r] r)]
        (deref (f) 5000 ::timeout)
        (let [s @state/*state]
          {:sent @sent :config (:config s) :dirty (:dirty s) :log (mapv str (:log s))}))
      (finally (reset! state/*state orig)))))

(defn- toggle-audio-run [config reply]
  (read-back-run driver/toggle-audio! config reply))

(deftest toggle-audio-follows-board
  (let [cfg {:stereo-en false :lock-audio-sw false :clock-rate :pal}]
    (testing "sends TOGGLE_AUDIO, takes only the stereo setting from the board"
      (let [r (toggle-audio-run cfg {:stereo-en true :clock-rate :ntsc})]
        (is (= [0x88] (:sent r)))
        (is (= (assoc cfg :stereo-en true) (:config r)))
        (is (true? (:dirty r)))))
    (testing "unchanged setting of older firmware"
      (let [r (toggle-audio-run cfg {:stereo-en false :clock-rate :ntsc})]
        (is (= [0x88] (:sent r)))
        (is (= cfg (:config r)))
        (is (false? (:dirty r)))))
    (testing "no reply keeps the config"
      (is (= cfg (:config (toggle-audio-run cfg nil)))))))

(deftest toggle-audio-refused-when-locked
  (let [cfg {:stereo-en true :lock-audio-sw true}
        r   (toggle-audio-run cfg {:stereo-en false :clock-rate :ntsc})]
    (is (empty? (:sent r)))
    (is (= cfg (:config r)))
    (is (some #(string/includes? % "locked") (:log r)))))

(defn- feature-button
  "Return the features screen button of `event-type`."
  [event-type config]
  (->> (features/features-section
        {:config      config
         :connection  {:status :connected :fw-line :v0_7 :fw-version "0.9.1" :pcb-version "1.5"}
         :hover-popup nil})
       (tree-seq coll? seq)
       (filter #(and (map? %) (= {:event/type event-type} (:on-action %))))
       first))

(deftest toggle-audio-button-follows-lock
  (is (false? (:disable (feature-button :toggle-audio {:lock-audio-sw false}))))
  (is (true? (:disable (feature-button :toggle-audio {:lock-audio-sw true}))))
  (require 'usbsid.events)
  (is (contains? (methods @(resolve 'usbsid.events/handle)) :toggle-audio)))

(def ^:private dual-config
  {:mirrored   false
   :flipped    false
   :clock-rate :pal
   :socket-one {:enabled true :dualsid false
                :sid1 {:id 0 :addr 0x00 :type :mos6581} :sid2 {:id 4 :addr 0xFF :type :na}}
   :socket-two {:enabled true :dualsid false
                :sid1 {:id 1 :addr 0x20 :type :mos8580} :sid2 {:id 4 :addr 0xFF :type :na}}})

(def ^:private flipped-config
  (-> dual-config
      (update-in [:socket-one :sid1] assoc :id 1 :addr 0x20)
      (update-in [:socket-two :sid1] assoc :id 0 :addr 0x00)
      (assoc :flipped true)))

(deftest hotflip-swaps-addresses
  (testing "sends HOTFLIP_SOCKETS, takes only ids, addresses and flipped from the board"
    (let [r (read-back-run driver/hotflip-sockets! dual-config
                           (assoc flipped-config :clock-rate :ntsc))]
      (is (= [0x4F] (:sent r)))
      (is (= flipped-config (:config r)))
      (is (true? (:dirty r)))))
  (testing "no reply keeps the config"
    (is (= dual-config (:config (read-back-run driver/hotflip-sockets! dual-config nil))))))

(deftest hotflip-refuses-mirrored-only
  (doseq [[label cfg] [["one socket" (assoc-in dual-config [:socket-two :enabled] false)]
                       ["triple"     (assoc-in dual-config [:socket-two :dualsid] true)]
                       ["dual"       dual-config]]]
    (testing label
      (is (= [0x4F] (:sent (read-back-run driver/hotflip-sockets! cfg flipped-config))))
      (is (false? (:disable (feature-button :hotflip-sockets cfg))))))
  (let [cfg (assoc dual-config :mirrored true)]
    (is (empty? (:sent (read-back-run driver/hotflip-sockets! cfg flipped-config))))
    (is (true? (:disable (feature-button :hotflip-sockets cfg))))))

;;; Mute

(deftest mute-sends-command-with-hold-argument
  (let [sent (atom [])
        orig @state/*state]
    (try
      (with-redefs [driver/connected?    (fn [] true)
                    driver/jv-sync-write (fn [p] (swap! sent conj (ub p)))]
        (deref (driver/mute-sids! true) 5000 ::timeout)
        (deref (driver/mute-sids! false) 5000 ::timeout))
      (is (= [[0xCC 1 0] [0xCD 1 0]] @sent))
      (finally (reset! state/*state orig))))
  (require 'usbsid.events)
  (is (contains? (methods @(resolve 'usbsid.events/handle)) :mute-sids)))
