;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; link_monitor_test.clj (Configtool tests)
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

(ns usbsid.link-monitor-test
  "Board refresh countdown, lost link and automatic reconnect, with a fake
  enumeration, a fake driver, a fake clock, no board open and a temporary prefs
  directory"
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.monitor :as monitor]
   [usbsid.state :as state]
   [usbsid.ui.main :as main]
   [usbsid.window-prefs :as w-prefs])
  (:import
   [java.nio.file Files]
   [java.nio.file.attribute FileAttribute]
   [java.util.concurrent CountDownLatch TimeUnit]
   [java.util.concurrent.locks ReentrantLock]
   [usbsid USBSIDDevice$DeviceInfo Config$Cfg]))

;;; Fixtures

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "link-monitor"
                                      (into-array FileAttribute []))))

(use-fixtures :each
  (fn [f]
    (let [dir (temp-dir)]
      (with-redefs [w-prefs/config-dir (fn [] dir)]
        (reset! state/*state state/initial-state)
        (driver/reset-link-monitor!)
        (try (f)
             (finally
               (driver/reset-link-monitor!)
               (reset! state/*state state/initial-state)))))))

;;; Fake host

(def serial-a "E660C0D1C7000A1A")
(def serial-b "E660C0D1C7000B2B")
(def serial-c "E660C0D1C7000C3C")
(def serial-d "E660C0D1C7000D4D")

(defn- info
  [serial index]
  (USBSIDDevice$DeviceInfo. serial "USBSID-Pico2 v1.5" (int 1)
                            [(int (inc index))] (int index)))

(defn- sim
  "Return a fake host with boards `serials` attached."
  [& serials]
  {:attached (atom (vec serials))
   :clock    (atom 100000)
   :calls    (atom [])
   :open     (atom nil)     ; serial of the open board
   :target   (atom "")
   :lost     (atom false)
   :opens?   (atom true)    ; result of an open
   :on-open  (atom nil)})   ; called inside an open

(defn- fake-open
  [{:keys [attached calls open target opens? on-open lost]}]
  (swap! calls conj [:open @target])
  (let [serial (if (= "" @target)
                 (first @attached)
                 (some #{@target} @attached))]
    (if (and serial @opens?)
      (do (reset! open serial)
          (reset! lost false)
          (state/set-connection! :connected "0.9.1" "1.5")
          (when-let [f @on-open] (f))
          true)
      false)))

(defn- with-sim*
  "Run `f` with every board access redefined to `host`. Deref every future
  inside `f`."
  [{:keys [attached clock calls open target lost] :as host} f]
  (with-redefs [driver/now-ms            (fn [] @clock)
                driver/connected?        (fn [] (some? @open))
                driver/jv-windows?       (fn [] false)
                driver/jv-setdriver      (fn [_] nil)
                driver/jv-enumerate      (fn []
                                           (swap! calls conj [:enumerate])
                                           (vec (map-indexed
                                                 (fn [i s] (info s i))
                                                 @attached)))
                driver/jv-settarget      (fn [s]
                                           (reset! target s)
                                           (swap! calls conj [:target s]))
                driver/jv-getserial      (fn [] (or @open ""))
                driver/jv-device-lost?   (fn []
                                           (swap! calls conj [:lost?])
                                           @lost)
                driver/jv-exit           (fn []
                                           (swap! calls conj [:exit])
                                           (reset! open nil))
                driver/jv-sendconfig-arg (fn [c a] (swap! calls conj [:send c a]))
                driver/jv-bootloader     (fn [] (swap! calls conj [:bootloader]))
                driver/open-board!       (fn [] (fake-open host))]
    (f)))

(defmacro ^:private with-sim
  [host & body]
  `(with-sim* ~host (fn [] ~@body)))

;;; Helpers

(defn- event!
  [type & {:as more}]
  (let [r (events/handle (merge {:event/type type} more))]
    (if (future? r) @r r)))

(defn- tick!
  "Run `n` ticks, one second of fake time apart."
  [{:keys [clock]} n]
  (dotimes [_ n]
    (swap! clock + 1000)
    (driver/link-tick!)))

(defn- calls-of [{:keys [calls]} k]
  (filter #(= k (first %)) @calls))

(defn- scans [host] (count (calls-of host :enumerate)))
(defn- targets [host] (map second (calls-of host :target)))
(defn- opens [host] (count (calls-of host :open)))
(defn- exits [host] (count (calls-of host :exit)))

(defn- waiting [] (get-in @state/*state [:reconnect :serial]))

(defn- status [] (get-in @state/*state [:connection :status]))

(defn- log-count [line]
  (count (filter #{line} (:log @state/*state))))

(defn- logged? [line]
  (pos? (log-count line)))

(defn- forget-calls! [{:keys [calls]}]
  (reset! calls []))

(defn- connected-sim
  "Return a fake host with `serials` attached and the first one open."
  [& serials]
  (let [{:keys [open] :as host} (apply sim serials)]
    (reset! open (first serials))
    (state/set-connection! :connected "0.9.1" "1.5")
    host))

(def waiting-a (str "Waiting up to 20 s for board " serial-a))
(def reconnected-a (str "Reconnected to board " serial-a))
(def cancelled "Automatic reconnect cancelled")
(def no-serial-line "Board serial unreadable, no automatic reconnect")

;;; Refresh countdown

(deftest countdown-while-disconnected
  (let [host (sim serial-a serial-b)]
    (with-sim host
      (tick! host 4)
      (is (zero? (scans host)))
      (tick! host 1)
      (is (= 1 (scans host)))
      (is (= [serial-a serial-b]
             (map :serial (get-in @state/*state [:boards :detected]))))
      (tick! host 4)
      (is (= 1 (scans host)))
      (tick! host 1)
      (is (= 2 (scans host))))
    (is (zero? (opens host)))
    (is (empty? (targets host)))))

(deftest nothing-opens-at-start
  (w-prefs/set-pref! :last-board {:serial serial-a :label "a"})
  (let [host (sim serial-a)]
    (with-sim host (tick! host 30))
    (is (zero? (opens host)))
    (is (nil? (waiting)))))

(deftest four-boards-nothing-opens-or-selected-at-start
  (testing "stale saved board from an old prefs file changes nothing"
    (w-prefs/set-pref! :last-board {:serial serial-b :label "b"})
    (let [host (sim serial-a serial-b serial-c serial-d)]
      (with-sim host (tick! host 30))
      (is (pos? (scans host)))
      (is (zero? (opens host)))
      (is (empty? (targets host)))
      (is (nil? (waiting)))
      (is (nil? (get-in @state/*state [:boards :selected]))))))

(deftest unchanged-list-writes-nothing
  (let [host   (sim serial-a serial-b)
        writes (atom 0)]
    (with-sim host
      (tick! host 5)
      (add-watch state/*state ::writes (fn [_ _ _ _] (swap! writes inc)))
      (try (tick! host 10)
           (finally (remove-watch state/*state ::writes))))
    (is (= 3 (scans host)))
    (is (zero? @writes))))

(deftest repeated-listing-failure-logs-once
  (let [host (sim)]
    (with-sim host
      (with-redefs [driver/jv-enumerate (fn [] (throw (RuntimeException. "gone")))]
        (tick! host 15)))
    (is (= 1 (log-count "List boards error: java.lang.RuntimeException - gone")))))

(deftest no-listing-while-connected
  (let [host (connected-sim serial-a serial-b)]
    (with-sim host (tick! host 30))
    (is (zero? (scans host)))
    (is (zero? (exits host)))
    (is (= 30 (count (calls-of host :lost?))))
    (is (= :connected (status)))))

(deftest countdown-restarts-after-disconnect
  (let [host (sim serial-a)]
    (with-sim host
      (tick! host 3)
      (event! :connect)
      (tick! host 3)
      (event! :disconnect)
      (forget-calls! host)
      (tick! host 4)
      (is (zero? (scans host)))
      (tick! host 1)
      (is (= 1 (scans host))))
    (testing "a manual disconnect arms nothing"
      (is (nil? (waiting))))))

(deftest tick-skipped-while-board-io-held
  (let [host (sim serial-a)
        ^ReentrantLock lock @#'driver/board-io
        held    (CountDownLatch. 1)
        release (CountDownLatch. 1)
        holder  (future (.lock lock)
                        (try (.countDown held)
                             (.await release 5 TimeUnit/SECONDS)
                             (finally (.unlock lock))))]
    (is (.await held 5 TimeUnit/SECONDS))
    (try
      (with-sim host (tick! host 10))
      (finally (.countDown release)))
    @holder
    (is (empty? @(:calls host)))))

;;; Lost link

(deftest lost-flag-closes-then-reconnects
  (let [host (connected-sim serial-a serial-b)]
    (with-sim host
      (reset! (:lost host) true)
      (tick! host 1)
      (is (= 1 (exits host)))
      (is (= :disconnected (status)))
      (is (= serial-a (waiting)))
      (is (logged? "Connection to the board lost"))
      (is (logged? waiting-a))
      (testing "no attempt before the settle time"
        (tick! host 1)
        (is (zero? (scans host))))
      (tick! host 1)
      (is (= :connected (status)))
      (is (= [serial-a] (targets host)))
      (is (nil? (waiting)))
      (is (logged? reconnected-a))
      (is (= serial-a (get-in @state/*state [:boards :selected]))))
    (testing "disconnect runs before the open"
      (is (= [:exit :open]
             (filter #{:exit :open} (map first @(:calls host))))))))

(deftest failed-config-read-is-a-lost-link
  (let [host (connected-sim serial-a)]
    (with-sim host
      (with-redefs [driver/do-read-config (fn [_] nil)]
        @(driver/read-config!))
      (is (zero? (exits host)))
      (tick! host 1)
      (is (= 1 (exits host)))
      (is (= serial-a (waiting))))))

(deftest invalid-config-reply-keeps-the-link
  (let [host (connected-sim serial-a)]
    (with-sim host
      (with-redefs [driver/do-read-config (fn [_] (byte-array 64))]
        @(driver/read-config!))
      (tick! host 3))
    (is (zero? (exits host)))
    (is (= :connected (status)))))

(deftest failed-net-read-is-a-lost-link
  (testing "no reply"
    (let [host (connected-sim serial-a)]
      (with-sim host
        (with-redefs [driver/read-raw (fn [_] nil)]
          (#'driver/do-read-net))
        (tick! host 1))
      (is (= serial-a (waiting)))))
  (testing "an invalid reply keeps the link"
    (driver/reset-link-monitor!)
    (let [host (connected-sim serial-a)]
      (with-sim host
        (with-redefs [driver/read-raw (fn [_] (byte-array 64))]
          (#'driver/do-read-net))
        (tick! host 1))
      (is (zero? (exits host))))))

(deftest failed-config-ack-is-a-lost-link
  (let [host (connected-sim serial-a)]
    (with-sim host
      (with-redefs [driver/jv-configack (fn [] nil)]
        (driver/config-acknowledged?))
      (tick! host 1))
    (is (= serial-a (waiting)))))

(deftest failed-request-ends-with-the-connection
  (let [host (connected-sim serial-a)]
    (with-sim host
      (with-redefs [driver/do-read-config (fn [_] nil)]
        @(driver/read-config!))
      (event! :disconnect)
      (event! :connect)
      (forget-calls! host)
      (tick! host 3))
    (is (zero? (exits host)))
    (is (= :connected (status)))))

(deftest lost-link-unreadable-serial
  (let [host (connected-sim "")]
    (with-sim host
      (reset! (:lost host) true)
      (tick! host 1)
      (is (= 1 (exits host)))
      (is (nil? (waiting)))
      (is (logged? no-serial-line))
      (tick! host 30))
    (is (zero? (opens host)))))

;;; Reboot triggers

(defn- sent [host]
  (map rest (calls-of host :send)))

(defn- check-reboot
  "Run `trigger!` on a connected host, expect `command` and a reconnect to the
  same board."
  [trigger! command]
  (let [host (connected-sim serial-a serial-b)]
    (with-sim host
      (trigger!)
      (is (= [command] (sent host)))
      (is (= 1 (exits host)))
      (is (= :disconnected (status)))
      (is (= serial-a (waiting)))
      (is (logged? waiting-a))
      (testing "the rebooting board leaves and returns"
        (reset! (:attached host) [serial-b])
        (tick! host 6)
        (is (zero? (opens host)))
        (reset! (:attached host) [serial-b serial-a])
        (tick! host 1)
        (is (= [serial-a] (targets host)))
        (is (= :connected (status)))
        (is (nil? (waiting)))
        (is (logged? reconnected-a))))))

(deftest save-reboot-reconnects
  (check-reboot #(event! :save-config)
                [(bit-and (.get Config$Cfg/SAVE_CONFIG) 0xff) 0]))

(deftest save-reboot-reconnects-among-four-boards
  (w-prefs/set-pref! :last-board {:serial serial-a :label "a"})
  (let [host (sim serial-a serial-b serial-c serial-d)]
    (reset! (:open host) serial-c)
    (state/set-connection! :connected "0.9.1" "1.5")
    (with-sim host
      (event! :save-config)
      (is (= serial-c (waiting)))
      (testing "no other board opens while it reboots"
        (reset! (:attached host) [serial-a serial-b serial-d])
        (tick! host 6)
        (is (zero? (opens host))))
      (testing "its own serial reopens, not a first or saved board"
        (reset! (:attached host) [serial-a serial-b serial-d serial-c])
        (tick! host 1)
        (is (= [serial-c] (targets host)))
        (is (= serial-c @(:open host)))
        (is (= :connected (status)))
        (is (nil? (waiting)))
        (is (= serial-c (get-in @state/*state [:boards :selected])))))))

(deftest reset-mcu-reconnects
  (check-reboot #(event! :reset-mcu)
                [(bit-and (.get Config$Cfg/RESET_USBSID) 0xff) 0]))

(deftest clock-link-change-reconnects
  (check-reboot #(event! :set-clock-link :value true)
                [driver/link-clock-cmd 1]))

(deftest clock-link-unchanged-stays-connected
  (let [host (connected-sim serial-a)]
    (with-sim host (event! :set-clock-link :value false))
    (is (= [[driver/link-clock-cmd 0]] (sent host)))
    (is (zero? (exits host)))
    (is (= :connected (status)))
    (is (nil? (waiting)))))

(deftest lost-link-during-clock-link-arms-once
  (let [host (connected-sim serial-a)]
    (with-sim host
      (with-redefs [driver/jv-sendconfig-arg (fn [_ _]
                                               (reset! (:lost host) true)
                                               (driver/link-tick!))]
        (event! :set-clock-link :value true)))
    (is (= 1 (exits host)))
    (is (= serial-a (waiting)))
    (is (= 1 (log-count waiting-a)))))

(deftest reboot-unreadable-serial
  (let [host (connected-sim "")]
    (with-sim host
      (event! :reset-mcu)
      (is (nil? (waiting)))
      (is (logged? no-serial-line))
      (tick! host 30))
    (is (zero? (opens host)))))

(deftest bootloader-no-reconnect
  (let [host (connected-sim serial-a)]
    (with-sim host
      (event! :bootloader)
      (is (= 1 (count (calls-of host :bootloader))))
      (is (= 1 (exits host)))
      (is (= :disconnected (status)))
      (is (nil? (waiting)))
      (is (logged? (str "Board in bootloader mode. "
                        "Flash new firmware, then reconnect.")))
      (tick! host 30))
    (is (zero? (opens host)))))

;;; Reconnect wait

(defn- reboot-away!
  "Reboot the open board of `host`, leaving `attached`."
  [host & attached]
  (event! :reset-mcu)
  (reset! (:attached host) (vec attached))
  (forget-calls! host))

(deftest board-back-at-the-deadline
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host)
      (tick! host 19)
      (is (= serial-a (waiting)))
      (reset! (:attached host) [serial-a])
      (tick! host 1))
    (is (= :connected (status)))
    (is (logged? reconnected-a))))

(deftest board-absent-gives-up
  (let [host (connected-sim serial-a)
        line (str "Board " serial-a " not found within 20 s, not reconnected")]
    (with-sim host
      (reboot-away! host)
      (tick! host 19)
      (is (= serial-a (waiting)))
      (is (not (logged? line)))
      (tick! host 1)
      (is (nil? (waiting)))
      (is (= 1 (log-count line)))
      (testing "back to the countdown, a late board stays closed"
        (reset! (:attached host) [serial-a])
        (forget-calls! host)
        (tick! host 4)
        (is (zero? (scans host)))
        (tick! host 16)
        (is (= 4 (scans host)))))
    (is (zero? (opens host)))
    (is (= 1 (log-count line)))))

(deftest only-another-board
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-b)
      (tick! host 40))
    (is (zero? (opens host)))
    (is (empty? (targets host)))
    (is (= :disconnected (status)))
    (is (nil? (waiting)))
    (is (logged? (str "Board " serial-a " not found, " serial-b
                      " - v1.5 attached")))))

(deftest board-listed-but-open-fails
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (reset! (:opens? host) false)
      (tick! host 5)
      (is (= serial-a (waiting)))
      (is (pos? (opens host)))
      (tick! host 20))
    (is (nil? (waiting)))
    (is (every? #{serial-a} (targets host)))
    (is (logged? (str "Board " serial-a
                      " did not open within 20 s, not reconnected")))))

(deftest open-succeeds-after-a-failure
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (reset! (:opens? host) false)
      (tick! host 3)
      (reset! (:opens? host) true)
      (tick! host 1))
    (is (= :connected (status)))
    (is (nil? (waiting)))))

(deftest throwing-open-keeps-waiting
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (with-redefs [driver/open-board! (fn []
                                         (reset! (:open host) serial-a)
                                         (throw (RuntimeException. "half")))]
        (tick! host 2))
      (testing "the half open board is closed"
        (is (nil? @(:open host)))
        (is (= serial-a (waiting))))
      (tick! host 1))
    (is (= :connected (status)))))

;;; Cancel

(deftest disconnect-cancels-the-wait
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (event! :disconnect)
      (is (nil? (waiting)))
      (is (logged? cancelled))
      (testing "no board is open to close"
        (is (zero? (exits host))))
      (tick! host 30))
    (is (zero? (opens host)))))

(deftest connect-cancels-the-wait
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-b)
      (event! :connect)
      (is (nil? (waiting)))
      (is (logged? cancelled))
      (is (= :connected (status)))
      (is (= [""] (targets host)))
      (reset! (:attached host) [serial-a serial-b])
      (tick! host 30))
    (is (= 1 (opens host)))
    (is (= serial-b @(:open host)))))

(deftest cancel-during-the-open-closes-the-board
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (reset! (:on-open host) driver/cancel-reconnect!)
      (tick! host 30))
    (is (= 1 (opens host)))
    (is (= 1 (exits host)))
    (is (= :disconnected (status)))
    (is (not (logged? reconnected-a)))))

(deftest cancel-during-the-listing-opens-nothing
  (let [host (connected-sim serial-a)]
    (with-sim host
      (reboot-away! host serial-a)
      (with-redefs [driver/jv-enumerate (fn []
                                          (driver/cancel-reconnect!)
                                          [(info serial-a 0)])]
        (tick! host 5)))
    (is (zero? (opens host)))))

;;; Monitor thread

(deftest monitor-start-stop
  (let [ran  (CountDownLatch. 3)
        info (promise)
        task (fn []
               (deliver info (let [t (Thread/currentThread)]
                               {:daemon (.isDaemon t) :name (.getName t)}))
               (.countDown ran))]
    (try
      (monitor/start! task 5)
      (monitor/start! task 5)
      (is (monitor/running?))
      (is (.await ran 5 TimeUnit/SECONDS))
      (is (= {:daemon true :name "usbsid-monitor"} (deref info 1000 nil)))
      (monitor/stop!)
      (is (not (monitor/running?)))
      (monitor/stop!)
      (monitor/start! task 5)
      (is (monitor/running?))
      (finally (monitor/stop!)))))

(deftest monitor-replaces-the-task
  (let [old-runs (atom 0)
        new-ran  (CountDownLatch. 3)]
    (try
      (monitor/start! #(swap! old-runs inc) 5)
      (monitor/start! #(.countDown new-ran) 5)
      (let [seen @old-runs]
        (is (.await new-ran 5 TimeUnit/SECONDS))
        (is (= seen @old-runs)))
      (finally (monitor/stop!)))))

(deftest tick-never-throws
  (with-redefs [driver/connected? (fn [] (throw (RuntimeException. "tick")))]
    (is (nil? (driver/link-tick!))))
  (testing "the lock is free again"
    (is (not (.isLocked ^ReentrantLock @#'driver/board-io)))))

;;; Title bar

(defn- disconnect-button
  [props]
  (-> (main/title-bar-right props) :children second :children second))

(deftest disconnect-enabled-while-waiting
  (let [props {:connection {:status :disconnected}
               :boards     {:detected [] :selected nil}}]
    (is (true? (:disable (disconnect-button props))))
    (is (false? (:disable (disconnect-button
                           (assoc props :reconnect {:serial serial-a})))))))
