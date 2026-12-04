;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; board_select_test.clj (Configtool tests)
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

(ns usbsid.board-select-test
  "Board picker events, connect by selection and the title bar view data, with
  a fake enumeration, no board open and a temporary prefs directory"
  (:require
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.boards :as boards]
   [usbsid.core :as core]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.state :as state]
   [usbsid.ui.main :as main]
   [usbsid.window-prefs :as w-prefs])
  (:import
   [java.nio.file Files]
   [java.nio.file.attribute FileAttribute]
   [usbsid USBSIDDevice$DeviceInfo]))

;;; Fixtures

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "board-select"
                                      (into-array FileAttribute []))))

(use-fixtures :each
  (fn [f]
    (let [dir (temp-dir)]
      (with-redefs [w-prefs/config-dir (fn [] dir)]
        (reset! state/*state state/initial-state)
        (f)
        (reset! state/*state state/initial-state)))))

;;; Helpers

(def serial-a "E660C0D1C7000A1A")
(def serial-b "E660C0D1C7000B2B")
(def serial-c "E660C0D1C7000C3C")
(def serial-d "E660C0D1C7000D4D")

(defn- info
  [serial index]
  (USBSIDDevice$DeviceInfo. serial "USBSID-Pico2 v1.5" (int 1)
                            [(int (inc index))] (int index)))

(defn- infos
  [& serials]
  (vec (map-indexed (fn [i s] (info s i)) serials)))

(defn- sim
  "Return a fake host: attached serials, calls made and the open result."
  [& serials]
  {:attached (atom (vec serials))
   :calls    (atom [])
   :result   (atom true)})

(defn- with-sim*
  "Run `f` with every board access redefined to `host`. Deref every future
  inside `f`."
  [{:keys [attached calls result]} f]
  (let [target (atom "")]
    (with-redefs [driver/connected?   (fn [] (= :connected
                                                (get-in @state/*state
                                                        [:connection :status])))
                  driver/jv-windows?  (fn [] false)
                  driver/jv-setdriver (fn [_] nil)
                  driver/jv-enumerate (fn []
                                        (swap! calls conj [:enumerate])
                                        (apply infos @attached))
                  driver/jv-settarget (fn [s]
                                        (reset! target s)
                                        (swap! calls conj [:target s]))
                  driver/jv-getserial (fn []
                                        (if (= "" @target)
                                          (first @attached)
                                          @target))
                  driver/open-board!  (fn []
                                        (swap! calls conj [:open])
                                        (when @result
                                          (state/set-connection! :connected
                                                                 "0.9.1" "1.5"))
                                        @result)]
      (f))))

(defmacro ^:private with-sim
  [host & body]
  `(with-sim* ~host (fn [] ~@body)))

(defn- event!
  [type & {:as more}]
  (let [r (events/handle (merge {:event/type type} more))]
    (if (future? r) @r r)))

(defn- selected [] (get-in @state/*state [:boards :selected]))

(defn- detected-serials []
  (mapv :serial (get-in @state/*state [:boards :detected])))

(defn- saved [] (w-prefs/get-pref :last-board nil))

(defn- remember! [serial]
  (w-prefs/set-pref! :last-board {:serial serial :label serial}))

(defn- logged? [line]
  (boolean (some #{line} (:log @state/*state))))

(defn- targets [{:keys [calls]}]
  (keep (fn [[k v]] (when (= :target k) v)) @calls))

(defn- opens [{:keys [calls]}]
  (count (filter #{[:open]} @calls)))

(defn- disconnect-state! []
  (state/set-connection! :disconnected nil nil))

;;; State

(deftest initial-boards
  (is (= {:detected [] :selected nil} (:boards state/initial-state)))
  (is (= (:boards state/initial-state)
         (:boards (core/ui-map-desc state/initial-state)))))

(deftest prefs-redirected
  (remember! serial-a)
  (is (.exists (io/file (w-prefs/config-dir) "prefs.edn")))
  (is (= serial-a (:serial (saved)))))

;;; Refresh

(deftest refresh-preselects-nothing
  (let [host (sim serial-a serial-b serial-c serial-d)]
    (remember! (.toLowerCase ^String serial-b))
    (with-sim host (event! :boards-refresh))
    (is (= [serial-a serial-b serial-c serial-d] (detected-serials)))
    (is (nil? (selected)))
    (is (zero? (opens host)))
    (is (empty? (targets host)))
    (testing "picker shows no board, CONNECT disabled"
      (let [view (main/title-bar-right @state/*state)
            box  (-> view :children first :children second)]
        (is (= :combo-box (:fx/type box)))
        (is (nil? (:value box)))
        (is (true? (:disable (-> view :children second :children second
                                 :children first))))))))

(deftest refresh-selection-rules
  (testing "stale saved board absent: nothing selected"
    (remember! serial-c)
    (with-sim (sim serial-a serial-b) (event! :boards-refresh))
    (is (nil? (selected))))
  (testing "a selection stays while detected"
    (remember! serial-a)
    (let [host (sim serial-a serial-b)]
      (with-sim host
        (swap! state/*state assoc-in [:boards :selected] serial-b)
        (event! :boards-refresh)
        (is (= serial-b (selected)))
        (reset! (:attached host) [serial-a serial-c])
        (event! :boards-refresh)
        (testing "a gone selection clears, no saved board takes over"
          (is (nil? (selected)))))))
  (testing "one board: no selection"
    (remember! serial-a)
    (with-sim (sim serial-a) (event! :boards-refresh))
    (is (= [serial-a] (detected-serials)))
    (is (nil? (selected)))))

(deftest refresh-while-connected
  (let [host (sim serial-a serial-b)]
    (state/set-connection! :connected "0.9.1" "1.5")
    (with-sim host (event! :boards-refresh))
    (is (empty? @(:calls host)))
    (is (= [] (detected-serials)))))

(deftest refresh-failure-keeps-list
  (let [host (sim serial-a serial-b)]
    (with-sim host
      (event! :boards-refresh)
      (with-redefs [driver/jv-enumerate (fn [] (throw (RuntimeException. "boom")))]
        (event! :boards-refresh)))
    (is (= [serial-a serial-b] (detected-serials)))
    (is (logged? "List boards error: java.lang.RuntimeException - boom"))))

;;; Selection

(deftest board-selected
  (with-sim (sim serial-a serial-b "")
    (event! :boards-refresh)
    (let [[a b unreadable] (get-in @state/*state [:boards :detected])]
      (event! :board-selected :fx/event b)
      (is (= serial-b (selected)))
      (testing "a nil value keeps the selection"
        (event! :board-selected :fx/event nil)
        (is (= serial-b (selected))))
      (testing "a pick saves nothing"
        (is (nil? (saved))))
      (testing "an unreadable board is not selectable"
        (event! :board-selected :fx/event unreadable)
        (is (nil? (selected))))
      (event! :board-selected :fx/event a)
      (is (= serial-a (selected))))))

;;; Connect

(deftest connect-no-board
  (let [host (sim)]
    (reset! (:result host) false)
    (with-sim host (event! :connect))
    (is (= [[:enumerate] [:target ""] [:open]] @(:calls host)))
    (is (nil? (saved)))))

(deftest connect-one-board
  (let [host (sim serial-a)]
    (with-sim host (event! :connect))
    (is (= [[:enumerate] [:target ""] [:open]] @(:calls host)))
    (is (= serial-a (selected)))
    (is (nil? (saved)))))

(deftest connect-one-other-board
  (remember! serial-a)
  (let [host (sim serial-b)]
    (with-sim host (event! :connect))
    (is (= [""] (targets host)))
    (is (= serial-b (selected)))
    (is (= serial-a (:serial (saved))))))

(deftest connect-one-unreadable-board
  (remember! serial-a)
  (let [host (sim "")]
    (with-sim host (event! :connect))
    (is (= [""] (targets host)))
    (is (= 1 (opens host)))
    (is (= serial-a (:serial (saved))))))

(deftest connect-selection
  (let [host (sim serial-a serial-b)]
    (with-sim host
      (event! :boards-refresh)
      (event! :board-selected
              :fx/event (second (get-in @state/*state [:boards :detected])))
      (event! :connect))
    (is (= [serial-b] (targets host)))
    (is (nil? (saved)))
    (is (= serial-b (selected)))))

(deftest connect-four-boards-stale-saved-board-refuses
  (remember! serial-b)
  (let [host (sim serial-a serial-b serial-c serial-d)]
    (with-sim host (event! :connect))
    (is (zero? (opens host)))
    (is (empty? (targets host)))
    (is (logged? "Choose a board before CONNECT"))
    (is (nil? (selected)))))

(deftest connect-stale-saved-board-absent
  (remember! serial-c)
  (let [host (sim serial-a serial-b)]
    (with-sim host (event! :connect))
    (is (zero? (opens host)))
    (is (empty? (targets host)))
    (is (logged? "Choose a board before CONNECT"))
    (is (= serial-c (:serial (saved))))
    (testing "a pick connects, saves nothing"
      (with-sim host
        (event! :board-selected
                :fx/event (first (get-in @state/*state [:boards :detected])))
        (event! :connect))
      (is (= [serial-a] (targets host)))
      (is (= serial-c (:serial (saved)))))))

(deftest connect-nothing-remembered
  (let [host (sim serial-a serial-b)]
    (with-sim host (event! :connect))
    (is (zero? (opens host)))
    (is (logged? "Choose a board before CONNECT"))
    (is (nil? (saved)))))

(deftest connect-selected-board-gone
  (remember! serial-a)
  (let [host (sim serial-a serial-b serial-c)]
    (with-sim host
      (event! :boards-refresh)
      (event! :board-selected
              :fx/event (second (get-in @state/*state [:boards :detected])))
      (reset! (:attached host) [serial-a serial-c])
      (event! :connect)
      (testing "no other board takes its place"
        (is (zero? (opens host)))
        (is (logged? (str "Board " serial-b " not found, choose a board")))
        (is (nil? (selected))))
      (testing "a second CONNECT refuses too, saved board unused"
        (let [choose "Choose a board before CONNECT"
              n      #(count (filter #{choose} (:log @state/*state)))
              before (n)]
          (event! :connect)
          (is (zero? (opens host)))
          (is (empty? (targets host)))
          (is (= (inc before) (n))))))))

(deftest connect-stale-saved-board-gone
  (remember! serial-b)
  (let [host (sim serial-a serial-b serial-c)]
    (with-sim host
      (event! :boards-refresh)
      (reset! (:attached host) [serial-a serial-c])
      (event! :connect))
    (is (zero? (opens host)))
    (is (logged? "Choose a board before CONNECT"))))

(deftest target-set-on-every-connect
  (let [host (sim serial-a serial-b)]
    (with-sim host
      (event! :boards-refresh)
      (event! :board-selected
              :fx/event (second (get-in @state/*state [:boards :detected])))
      (event! :connect)
      (disconnect-state!)
      (reset! (:attached host) [serial-a])
      (event! :connect))
    (is (= [serial-b ""] (targets host)))
    (is (= serial-a (selected)))
    (is (nil? (saved)))))

(deftest connect-failure-saves-nothing
  (remember! serial-a)
  (let [host (sim serial-a serial-b)]
    (reset! (:result host) false)
    (with-sim host
      (event! :boards-refresh)
      (event! :board-selected
              :fx/event (second (get-in @state/*state [:boards :detected])))
      (event! :connect))
    (is (= [serial-b] (targets host)))
    (is (= serial-a (:serial (saved))))))

(deftest connect-twice
  (let [host (sim serial-a)]
    (with-sim host
      (event! :connect)
      (event! :connect))
    (is (= 1 (opens host)))))

(deftest connect-after-failed-listing
  (let [host (sim serial-a)]
    (with-sim host
      (with-redefs [driver/jv-enumerate (fn [] (throw (RuntimeException. "boom")))]
        (event! :connect)))
    (is (= [""] (targets host)))
    (is (= 1 (opens host)))))

;;; Plan

(deftest plan-ignores-case
  (let [list [{:serial serial-a} {:serial serial-b}]]
    (is (= {:target serial-b}
           (boards/connect-plan list (.toLowerCase ^String serial-b))))
    (is (= {:target ""} (boards/connect-plan [] serial-a)))))

(deftest plan-four-boards-without-selection
  (let [list (mapv #(hash-map :serial %) [serial-a serial-b serial-c serial-d])]
    (is (= {:refuse "Choose a board before CONNECT"}
           (boards/connect-plan list nil)))
    (is (not (contains? (boards/connect-plan list nil) :target)))))

;;; Title bar view data

(def ^:private one-board
  [{:serial serial-a :label "A" :short-label "a"}])

(def ^:private two-boards
  [{:serial serial-a :label "A" :short-label "a"}
   {:serial serial-b :label "B" :short-label "b"}])

(defn- right
  [status detected selection]
  (main/title-bar-right {:connection {:status status}
                         :boards     {:detected detected
                                      :selected selection}}))

(defn- combo
  [view]
  (-> view :children first :children second))

(deftest title-bar-without-picker
  (doseq [status [:disconnected :connected]
          :let [plain (right status [] nil)]]
    (testing "the connection controls alone"
      (is (= :v-box (:fx/type plain)))
      (is (= [:label :h-box] (mapv :fx/type (:children plain))))
      (is (= ["CONNECT" "DISCONNECT"]
             (mapv :text (-> plain :children second :children)))))
    (testing "one board changes nothing"
      (is (= plain (right status one-board serial-a))))))

(deftest title-bar-with-picker
  (let [view (right :disconnected two-boards serial-b)
        box  (combo view)]
    (is (= :h-box (:fx/type view)))
    (is (= (right :disconnected [] nil) (second (:children view))))
    (is (= "BOARD" (-> view :children first :children first :text)))
    (is (= :combo-box (:fx/type box)))
    (is (= two-boards (:items box)))
    (is (= (second two-boards) (:value box)))
    (is (= "B" (-> box :tooltip :text)))
    (is (false? (:disable box)))
    (is (= {:event/type :board-selected} (:on-value-changed box)))
    (is (= {:event/type :boards-refresh} (:on-showing box)))))

(deftest title-bar-picker-states
  (testing "nothing selected"
    (let [box (combo (right :disconnected two-boards nil))]
      (is (nil? (:value box)))
      (is (not (contains? box :tooltip)))))
  (testing "locked while connected, showing the board"
    (let [box (combo (right :connected two-boards serial-a))]
      (is (true? (:disable box)))
      (is (= (first two-boards) (:value box))))))

(defn- connect-button
  [view]
  (-> view :children second :children second :children first))

(deftest connect-disabled-without-choice
  (testing "picker without a selection"
    (is (true? (:disable (connect-button (right :disconnected two-boards nil))))))
  (testing "a selection enables"
    (is (false? (:disable (connect-button
                           (right :disconnected two-boards serial-a))))))
  (testing "no picker stays enabled"
    (is (false? (:disable (-> (right :disconnected one-board nil)
                              :children second :children first))))))

(deftest choice-message-logged-once
  (remember! serial-c)
  (let [host (sim serial-a serial-b)
        text "Choose a board before CONNECT"]
    (with-sim host
      (event! :boards-refresh)
      (event! :boards-refresh))
    (is (= 1 (count (filter #{text} (:log @state/*state)))))))

(deftest picker-cells
  (is (= {:text "A" :disable false}
         (main/board-list-cell (first two-boards))))
  (is (= {:text "<no serial>" :disable true :opacity 0.4}
         (main/board-list-cell {:serial "" :label "<no serial>"})))
  (is (= {:text "a"} (main/board-button-cell (first two-boards)))))

(deftest title-bar-uses-right-side
  (with-redefs [main/logo-image (fn [] nil)]
    (let [props {:connection {:status :disconnected}
                 :boards     {:detected two-boards :selected nil}}]
      (is (= (main/title-bar-right props)
             (:right (main/title-bar props)))))))
