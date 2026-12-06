;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; clone_ui_test.clj (Configtool)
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

(ns usbsid.clone-ui-test
  "Clone chip UI state helpers and event handlers with a stubbed driver"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.state :as state]
   [usbsid.ui.dialogs :as dialogs]))

(use-fixtures :each
  (fn [f]
    (reset! state/*state state/initial-state)
    (with-redefs [driver/run-clone-plan! (fn [& _] (future {:ok false :message "stub"}))]
      (f))
    (reset! state/*state state/initial-state)))

(def caps-ok
  {:ok true :status 0 :chip :armsid :chip-type 3
   :sid-types [:mos8580 :mos6581] :variants-8580 1 :variants-6581 1
   :persistence :volatile :flags #{:sid-ok :set-type :read-type}})

(defn- setup!
  "Put a connected board with an ARMSID in socket one into the state."
  [& {:keys [connected] :or {connected true}}]
  (swap! state/*state assoc
         :connection {:status (if connected :connected :disconnected)
                      :fw-version "0.9.1" :features 0x00
                      :chipone :armsid :chiptwo :real}
         :config {:need-confirmation false :mirrored false
                  :socket-one {:chiptype :armsid :enabled true :dualsid false
                               :sid1 {:type :mos6581}}
                  :socket-two {:chiptype :real :enabled true :dualsid false
                               :sid1 {:type :mos8580}}}))

(defn- ui [& path] (get-in @state/*state (into [:clone-ui] path)))

;;; State helpers

(deftest ui-assoc-and-update
  (state/clone-ui-assoc! :socket-one :msg "x" :chip :armsid)
  (is (= {:msg "x" :chip :armsid} (ui :socket-one)))
  (state/clone-ui-update! assoc-in [:selected :armsid] :socket-two)
  (is (= :socket-two (ui :selected :armsid)))
  (is (= "x" (:msg (:socket-one (state/clone-ui-assoc! :socket-two :msg "y"))))))

(deftest try-busy-is-exclusive
  (is (true? (state/clone-ui-try-busy! :socket-one)))
  (is (true? (ui :socket-one :busy)))
  (testing "a second call, whatever the socket, is refused"
    (is (false? (state/clone-ui-try-busy! :socket-one)))
    (is (false? (state/clone-ui-try-busy! :socket-two)))
    (is (nil? (ui :socket-two :busy))))
  (is (true? (state/clone-busy? (ui))))
  (state/clone-ui-assoc! :socket-one :busy false)
  (is (false? (state/clone-busy? (ui))))
  (is (true? (state/clone-ui-try-busy! :socket-two))))

(deftest disconnect-clears-clone-ui
  (setup!)
  (state/clone-ui-assoc! :socket-one :chip :armsid :caps {1 caps-ok})
  (state/set-connection! :disconnected nil nil)
  (is (not (contains? @state/*state :clone-ui))))

(deftest chip-change-prunes-the-entry
  (setup!)
  (state/clone-ui-assoc! :socket-one :chip :armsid :msg "a")
  (state/clone-ui-assoc! :socket-two :msg "no chip yet")
  (testing "the same chip keeps it, an entry without :chip stays"
    (state/set-chiptype! :chipone :armsid)
    (is (= "a" (ui :socket-one :msg)))
    (is (= "no chip yet" (ui :socket-two :msg))))
  (testing "another chip drops the entry of that socket only"
    (state/set-chiptype! :chipone :skpico)
    (is (nil? (ui :socket-one)))
    (is (some? (ui :socket-two)))))

(deftest prune-without-clone-ui
  (is (= @state/*state (state/prune-clone-ui @state/*state))))

;;; Events

(deftest open-reads-caps-off-thread
  (setup!)
  (let [calls (atom [])]
    (with-redefs [driver/clone-caps (fn [s n] (swap! calls conj [s n]) caps-ok)]
      (let [f (events/handle {:event/type :clone-open :section :armsid})]
        (is (future? f))
        @f))
    (is (= [[1 1]] @calls))
    (is (= {1 caps-ok} (ui :socket-one :caps)))
    (is (= :armsid (ui :socket-one :chip)))
    (is (false? (ui :socket-one :busy)))
    (is (= :socket-one (ui :selected :armsid)))))

(deftest open-reads-both-sids-of-a-dual-socket
  (setup!)
  (swap! state/*state assoc-in [:config :socket-one :dualsid] true)
  (let [calls (atom [])]
    (with-redefs [driver/clone-caps (fn [s n] (swap! calls conj [s n]) (when (= n 1) caps-ok))]
      @(events/handle {:event/type :clone-open :section :armsid}))
    (is (= [[1 1] [1 2]] @calls))
    (is (= {:ok false :status nil} (ui :socket-one :caps 2)))))

(deftest open-refuses-without-io
  (let [calls (atom 0)]
    (with-redefs [driver/clone-caps (fn [& _] (swap! calls inc) caps-ok)]
      (testing "disconnected"
        (setup! :connected false)
        (is (nil? (events/handle {:event/type :clone-open :section :armsid}))))
      (testing "no such chip in a socket"
        (setup!)
        (is (nil? (events/handle {:event/type :clone-open :section :sidemu}))))
      (testing "navigate with another chip in the socket config"
        (swap! state/*state assoc-in [:connection :chipone] :fpgasid)
        (is (nil? (events/handle {:event/type :navigate :section :fpgasid})))))
    (is (zero? @calls))))

(deftest navigate-opens-a-clone-section
  (setup!)
  (with-redefs [driver/clone-caps (fn [_ _] caps-ok)]
    (events/handle {:event/type :navigate :section :armsid})
    (is (= :armsid (:active-section @state/*state)))
    (loop [n 0] (when (and (< n 200) (ui :socket-one :busy)) (Thread/sleep 10) (recur (inc n))))
    (is (= {1 caps-ok} (ui :socket-one :caps)))))

(defn- ready!
  "Caps loaded, 8580 staged on SID 1."
  []
  (setup!)
  (swap! state/*state assoc :clone-ui
         {:socket-one {:chip :armsid :caps {1 caps-ok}
                       :type-staged {1 {:type :mos8580 :variant 0}}}}))

(deftest set-type-refuses-while-busy
  (ready!)
  (state/clone-ui-assoc! :socket-two :busy true)
  (let [calls (atom 0)]
    (with-redefs [driver/clone-set-sidtype! (fn [& _] (swap! calls inc) (future {:ok true}))
                  driver/read-config!       (fn [] (swap! calls inc) (future nil))]
      (is (nil? (events/handle {:event/type :clone-set-type :section :armsid
                                :socket :socket-one :sid 1}))))
    (is (zero? @calls))
    (is (true? (ui :socket-two :busy)))))

(deftest set-type-applies-and-rereads
  (ready!)
  (let [calls (atom [])]
    (with-redefs [driver/clone-set-sidtype!
                  (fn [& a] (swap! calls conj (into [:set] a))
                    (future {:ok true :status 0 :type 2 :variant 0 :persisted false
                             :message "Applied and verified"}))
                  driver/read-config! (fn [] (swap! calls conj [:read]) (future nil))]
      @(events/handle {:event/type :clone-set-type :section :armsid :socket :socket-one :sid 1}))
    (is (= [[:set 1 1 2 0] [:read]] @calls))
    (is (= "Applied and verified, live only" (ui :socket-one :sid-msgs 1)))
    (is (nil? (ui :socket-one :type-staged 1)))
    (is (false? (ui :socket-one :busy)))))

(defn- tesid-ready!
  "TESID in socket one, 8580 staged, filter and waveforms sent before."
  [sent]
  (setup!)
  (swap! state/*state #(-> %
                           (assoc-in [:connection :chipone] :tesid)
                           (assoc-in [:config :socket-one :chiptype] :tesid)))
  (swap! state/*state assoc :clone-ui
         {:socket-one (cond-> {:chip :tesid
                               :caps {1 (assoc caps-ok :chip :tesid :chip-type 10
                                               :flags #{:sid-ok :set-type})}
                               :type-staged {1 {:type :mos8580 :variant 0}}}
                        sent (assoc :tesid-sent sent))}))

(deftest set-type-resends-tesid-settings
  (let [ok-set (fn [& _] (future {:ok true :status 0 :type 2 :variant 0 :persisted false
                                  :message "Applied"}))]
    (testing "the last sent settings go out again"
      (tesid-ready! {:filter 1 :alt-noise 1})
      (let [plans (atom [])]
        (with-redefs [driver/clone-set-sidtype! ok-set
                      driver/read-config!       (fn [] (future nil))
                      driver/run-clone-plan!    (fn [chip socket sid plan & _]
                                                  (swap! plans conj [chip socket sid (:body plan)])
                                                  (future {:ok true}))]
          @(events/handle {:event/type :clone-set-type :section :tesid :socket :socket-one :sid 1}))
        (is (= [[:tesid 1 1 [[:w 0x1C 0xE1 30] [:w 0x1F 0x54 30] [:w 0x1E 0x51 30] [:w 0x1D 0xC8 30]]]]
               @plans))
        (is (re-find #"sent again" (ui :socket-one :sid-msgs 1)))))
    (testing "nothing sent before, nothing sent again"
      (tesid-ready! nil)
      (let [plans (atom 0)]
        (with-redefs [driver/clone-set-sidtype! ok-set
                      driver/read-config!       (fn [] (future nil))
                      driver/run-clone-plan!    (fn [& _] (swap! plans inc) (future {:ok true}))]
          @(events/handle {:event/type :clone-set-type :section :tesid :socket :socket-one :sid 1}))
        (is (zero? @plans))))))

(deftest set-type-rejects-a-reply-of-another-type
  (ready!)
  (with-redefs [driver/clone-set-sidtype! (fn [& _] (future {:ok true :status 0 :type 3 :variant 0}))
                driver/read-config!       (fn [] (future nil))]
    @(events/handle {:event/type :clone-set-type :section :armsid :socket :socket-one :sid 1}))
  (is (re-find #"instead of" (ui :socket-one :sid-msgs 1)))
  (is (some? (ui :socket-one :type-staged 1))))

(deftest set-type-refusal-skips-the-reread
  (ready!)
  (let [reads (atom 0)]
    (with-redefs [driver/clone-set-sidtype!
                  (fn [& _] (future {:ok false :status nil :error :busy :message "The bus is busy"}))
                  driver/read-config! (fn [] (swap! reads inc) (future nil))]
      @(events/handle {:event/type :clone-set-type :section :armsid :socket :socket-one :sid 1}))
    (is (zero? @reads))
    (is (= "The bus is busy" (ui :socket-one :sid-msgs 1)))))

(deftest stage-events
  (ready!)
  (events/handle {:event/type :clone-stage-type :section :armsid :socket :socket-one :sid 1
                  :fx/event "MOS6581"})
  (is (= {:type :mos6581 :variant 0} (ui :socket-one :type-staged 1)))
  (events/handle {:event/type :clone-stage-type :section :armsid :socket :socket-one :sid 1
                  :fx/event "bogus"})
  (is (= {:type :mos6581 :variant 0} (ui :socket-one :type-staged 1))))

(deftest sync-confirms-then-reports-four-results
  (ready!)
  (let [shown (atom nil) fut (atom nil) calls (atom [])]
    (with-redefs [dialogs/confirm! (fn [title text on-ok]
                                     (reset! shown [title text])
                                     (reset! fut (on-ok)))
                  driver/clone-sync! (fn [mask] (swap! calls conj [:sync mask])
                                       (future {:ok true :status 0 :statuses [0 0xFF 0xFF 0xFF]}))
                  driver/read-config! (fn [] (swap! calls conj [:read]) (future nil))]
      (events/handle {:event/type :clone-sync :section :armsid :socket :socket-one})
      @@fut)
    (is (re-find #"stores nothing" (second @shown)))
    (is (= [[:sync 1] [:read]] @calls))
    (let [lines (string/split-lines (ui :socket-one :msg))]
      (is (= 4 (count lines)))
      (is (= "Socket 1 SID 2: Not selected" (second lines))))
    (is (false? (ui :socket-one :busy)))))

(deftest sync-refused-while-busy-shows-no-dialog
  (ready!)
  (state/clone-ui-assoc! :socket-one :busy true)
  (let [shown (atom false)]
    (with-redefs [dialogs/confirm! (fn [& _] (reset! shown true))]
      (events/handle {:event/type :clone-sync :section :armsid :socket :socket-one}))
    (is (false? @shown))))

(deftest run-plan-hook
  (ready!)
  (let [seen (atom nil) got (atom nil)]
    (with-redefs [driver/run-clone-plan!
                  (fn [chip s sid plan opts] (reset! seen [chip s sid plan opts])
                    (future {:ok true :reads [1]}))]
      @(events/handle {:event/type :clone-run-plan :section :armsid :socket :socket-one
                       :plan-fn (fn [entry] {:enter [] :body [[:r 0 0]] :exit [] :chip (:chip entry)})
                       :on-result #(reset! got %)}))
    (is (= [:armsid 1 1 {:enter [] :body [[:r 0 0]] :exit [] :chip :armsid} {}] @seen))
    (is (= {:ok true :reads [1]} @got))
    (is (= "Done." (ui :socket-one :msg)))
    (is (false? (ui :socket-one :busy)))
    (testing "a nil plan runs nothing"
      (let [n (atom 0)]
        (with-redefs [driver/run-clone-plan! (fn [& _] (swap! n inc) (future {:ok true}))]
          @(events/handle {:event/type :clone-run-plan :section :armsid :socket :socket-one
                           :plan-fn (fn [_] nil)}))
        (is (zero? @n))
        (is (= "Nothing to do." (ui :socket-one :msg)))))))

(deftest run-and-failure-clears-busy
  (ready!)
  (with-redefs [driver/clone-set-sidtype! (fn [& _] (throw (ex-info "boom" {})))]
    @(events/handle {:event/type :clone-set-type :section :armsid :socket :socket-one :sid 1}))
  (is (false? (ui :socket-one :busy)))
  (is (re-find #"Clone error" (ui :socket-one :msg))))
