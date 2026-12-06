;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; bus_test.clj (Configtool)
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

(ns usbsid.sid.bus-test
  "Plan model, merge, gate and executor tests with a fake io"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.config-model :as cm]
   [usbsid.sid.bus :as bus]))

(defn fake-io
  "Return `[io calls]`. `reads` is a seq of values returned by `:read!`
  (nil = timeout); `fail-on` is a set of call kinds that throw."
  ([reads] (fake-io reads #{}))
  ([reads fail-on]
   (let [calls (atom [])
         q     (atom (seq reads))
         rec   (fn [kind & args]
                 (swap! calls conj (into [kind] args))
                 (when (contains? fail-on kind)
                   (throw (ex-info (str "boom " (name kind)) {}))))]
     [{:write-batch! (fn [w] (rec :write w))
       :read!        (fn [a c]
                       (rec :read a c)
                       (let [v (first @q)] (swap! q next) v))
       :flush!       (fn [] (rec :flush))
       :sleep-ms!    (fn [ms] (rec :sleep ms))
       :delay!       (fn [n] (rec :delay n))}
      calls])))

(def exit-steps [[:w 0x1D 0x00 6] [:w 0x1E 0x00 6]])
(def exit-calls [[:write [[0x1D 0 6] [0x1E 0 6]]]])

;;; addressing

(deftest abs-addr-bases
  (is (= 0x1D (bus/abs-addr 0x00 0x1D)))
  (is (= 0x3D (bus/abs-addr 0x20 0x1D)))
  (is (= 0x20 (bus/abs-addr 0x20 0x00)))
  (is (= 0x7F (bus/abs-addr 0x60 0x1F)))
  (is (thrown? clojure.lang.ExceptionInfo (bus/abs-addr 0x10 0x01)))
  (is (thrown? clojure.lang.ExceptionInfo (bus/abs-addr 0x00 0x20)))
  (is (thrown? clojure.lang.ExceptionInfo (bus/abs-addr 0x00 -1))))

;;; plan model

(deftest plan-constructors
  (is (= {:enter [] :body [[:cyc 4]] :exit []} (bus/plan [[:cyc 4]])))
  (is (= {:enter [[:cyc 1]] :body [[:cyc 2]] :exit [[:cyc 3]]}
         (bus/plan (list [:cyc 1]) [[:cyc 2]] [[:cyc 3]]))))

(deftest step-validation
  (is (nil? (bus/validate-plan (bus/plan [[:w 0x1D 0x50 6] [:cyc 4] [:r 0x1E 6] [:expect 0x53]
                                          [:r 0x1E 6 :id] [:ms 10]]))))
  (is (some? (bus/validate-plan (bus/plan [[:w 0x1D 0x50]]))))
  (is (some? (bus/validate-plan (bus/plan [[:w 0x20 0x50 6]]))))
  (is (some? (bus/validate-plan (bus/plan [[:w 0x1D 0x100 6]]))))
  (is (some? (bus/validate-plan (bus/plan [[:nope 1]]))))
  (is (some? (bus/validate-plan (bus/plan [[:expect 1]]))))
  (is (some? (bus/validate-plan (bus/plan [[:w 0x1D 1 6] [:expect 1]]))))
  (is (some? (bus/validate-plan (bus/plan [] [] [[:ms -1]])))))

;;; merge

(deftest merge-basic-order
  (is (= [[:batch [[0x1D 0x50 6] [0x1E 0x44 4]]]
          [:r 0x1E 6]
          [:batch [[0x1D 0 6]]]]
         (bus/merge-writes [[:w 0x1D 0x50 6] [:w 0x1E 0x44 4] [:r 0x1E 6] [:w 0x1D 0 6]]))))

(deftest merge-with-base
  (is (= [[:batch [[0x3D 0x50 6]]] [:cyc 4] [:batch [[0x3E 0x44 6]]] [:r 0x3E 6]]
         (bus/merge-writes [[:w 0x1D 0x50 6] [:cyc 4] [:w 0x1E 0x44 6] [:r 0x1E 6]] 0x20))))

(deftest merge-limit-15
  (let [ws (mapv (fn [i] [:w (mod i 0x20) i 6]) (range 15))
        r15 (bus/merge-writes ws)
        r16 (bus/merge-writes (conj ws [:w 1 99 6]))
        r31 (bus/merge-writes (mapv (fn [i] [:w 2 i 6]) (range 31)))]
    (is (= 1 (count r15)))
    (is (= 15 (count (second (first r15)))))
    (is (= [15 1] (mapv #(count (second %)) r16)))
    (is (= [15 15 1] (mapv #(count (second %)) r31)))
    (is (every? #(= :batch (first %)) r31))))

(deftest merge-boundaries
  (testing "reads, delays, sleeps and expects break runs and pass through"
    (is (= [[:batch [[1 1 6]]] [:r 2 6 :t] [:expect 5] [:batch [[3 3 6] [4 4 6]]]
            [:ms 10] [:batch [[5 5 6]]] [:cyc 8] [:batch [[6 6 6]]]]
           (bus/merge-writes [[:w 1 1 6] [:r 2 6 :t] [:expect 5] [:w 3 3 6] [:w 4 4 6]
                              [:ms 10] [:w 5 5 6] [:cyc 8] [:w 6 6 6]]))))
  (testing "a long run split by a read restarts the count"
    (let [run (mapv (fn [i] [:w 1 i 6]) (range 10))
          out (bus/merge-writes (vec (concat run [[:r 1 6]] run)))]
      (is (= [10 nil 10] (mapv #(when (= :batch (first %)) (count (second %))) out)))))
  (is (= [] (bus/merge-writes [])))
  (is (= [[:cyc 3]] (bus/merge-writes [[:cyc 3]]))))

;;; executor

(deftest executor-ordering-and-flush
  (let [[io calls] (fake-io [0x53 0x00])
        p (bus/plan [[:w 0x1D 0x50 6] [:w 0x1E 0x44 6] [:r 0x1E 6 :id] [:expect 0x53]
                     [:w 0x1D 0x00 6] [:ms 100] [:r 0x1D 6]])
        res (bus/run-plan! io p)]
    (is (= {:ok true :reads [0x53 0x00] :by-tag {:id 0x53}} res))
    (is (= [[:write [[0x1D 0x50 6] [0x1E 0x44 6]]]
            [:flush] [:read 0x1E 6]
            [:write [[0x1D 0 6]]]
            [:flush] [:sleep 105]
            [:flush] [:read 0x1D 6]
            [:flush]]
           @calls)
        "enter first, flush before read and ms, final flush")))

(deftest executor-stage-order-and-delay
  (let [[io calls] (fake-io [])
        res (bus/run-plan! io {:enter [[:w 1 1 6]] :body [[:cyc 4] [:w 2 2 6]] :exit [[:w 3 3 6]]})]
    (is (:ok res))
    (is (= [[:write [[1 1 6]]] [:delay 4] [:write [[2 2 6]]] [:write [[3 3 6]]] [:flush]]
           @calls))))

(deftest executor-base-and-tags
  (let [[io calls] (fake-io [0x4E 0x4F])
        res (bus/run-plan! io (bus/plan [[:r 0x1E 6 :a] [:r 0x1F 6 :b]]) {:base 0x20})]
    (is (= [0x4E 0x4F] (:reads res)))
    (is (= {:a 0x4E :b 0x4F} (:by-tag res)))
    (is (= [[:read 0x3E 6] [:read 0x3F 6]] (filterv #(= :read (first %)) @calls)))))

(deftest executor-ms-margin
  (let [[io calls] (fake-io [])]
    (bus/run-plan! io (bus/plan [[:ms 2]]))
    (is (some #{[:sleep 7]} @calls))
    (let [[io2 calls2] (fake-io [])]
      (bus/run-plan! io2 (bus/plan [[:ms 2]]) {:ms-margin 0})
      (is (some #{[:sleep 2]} @calls2)))))

(deftest executor-exit-on-read-timeout
  (let [[io calls] (fake-io [nil])
        res (bus/run-plan! io (bus/plan [[:w 0x19 0xEE 6]]
                                        [[:r 0x1E 6] [:w 0x1D 0x01 6]]
                                        exit-steps))]
    (is (false? (:ok res)))
    (is (= :body (:stage res)))
    (is (re-find #"timeout" (:error res)))
    (is (= exit-calls (filterv #(= :write (first %)) (drop 3 @calls))))
    (is (not-any? #{[:write [[0x1D 1 6]]]} @calls) "no body step after the timeout")
    (is (= exit-calls (vector (last (filter #(= :write (first %)) @calls)))))))

(deftest executor-timeout-in-enter-still-exits
  (let [[io calls] (fake-io [nil])
        res (bus/run-plan! io {:enter [[:r 0x1E 6]] :body [[:w 1 1 6]] :exit exit-steps})]
    (is (= :enter (:stage res)))
    (is (= [[:flush] [:read 0x1E 6] [:write [[0x1D 0 6] [0x1E 0 6]]] [:flush]] @calls))))

(deftest executor-expect-mismatch
  (let [[io calls] (fake-io [0x10])
        res (bus/run-plan! io (bus/plan [] [[:r 0x1E 6] [:expect 0x53] [:w 1 1 6]] exit-steps))]
    (is (false? (:ok res)))
    (is (= :body (:stage res)))
    (is (re-find #"expect" (:error res)))
    (is (some #{[:write [[0x1D 0 6] [0x1E 0 6]]]} @calls))
    (is (not-any? #{[:write [[1 1 6]]]} @calls))))

(deftest executor-exit-on-thrown-exception
  (testing "write-batch! throws in the body, exit still attempted"
    (let [attempts (atom [])
          io {:write-batch! (fn [w]
                              (swap! attempts conj w)
                              (when (= 1 (count @attempts)) (throw (ex-info "usb gone" {}))))
              :read! (fn [_ _] 0) :flush! (fn []) :sleep-ms! (fn [_])}
          res (bus/run-plan! io (bus/plan [] [[:w 1 1 6]] exit-steps))]
      (is (false? (:ok res)))
      (is (= "usb gone" (:error res)))
      (is (= :body (:stage res)))
      (is (= [[[1 1 6]] [[0x1D 0 6] [0x1E 0 6]]] @attempts))))
  (testing "non-Exception throwable also runs exit"
    (let [attempts (atom [])
          io {:write-batch! (fn [w] (swap! attempts conj w))
              :read! (fn [_ _] (throw (AssertionError. "bad")))
              :flush! (fn []) :sleep-ms! (fn [_])}
          res (bus/run-plan! io (bus/plan [] [[:r 1 6]] [[:w 3 3 6]]))]
      (is (false? (:ok res)))
      (is (= [[[3 3 6]]] @attempts))))
  (testing "interrupt during sleep runs exit and keeps the interrupt flag"
    (let [attempts (atom [])
          io {:write-batch! (fn [w] (swap! attempts conj w))
              :read! (fn [_ _] 0) :flush! (fn [])
              :sleep-ms! (fn [_] (throw (InterruptedException. "stop")))}
          res (bus/run-plan! io (bus/plan [] [[:ms 5]] [[:w 3 3 6]]))
          flag (Thread/interrupted)]
      (is (false? (:ok res)))
      (is (= [[[3 3 6]]] @attempts))
      (is (true? flag)))))

(deftest executor-exit-failure-reported
  (testing "exit fails after a good body"
    (let [io {:write-batch! (fn [w] (when (= [[3 3 6]] w) (throw (ex-info "exit boom" {}))))
              :read! (fn [_ _] 0) :flush! (fn []) :sleep-ms! (fn [_])}
          res (bus/run-plan! io (bus/plan [] [[:w 1 1 6]] [[:w 3 3 6]]))]
      (is (false? (:ok res)))
      (is (= :exit (:stage res)))
      (is (= "exit boom" (:error res)))
      (is (= ["exit boom"] (:exit-errors res)))))
  (testing "body error is kept, exit error is added"
    (let [io {:write-batch! (fn [_] (throw (ex-info "always" {})))
              :read! (fn [_ _] 0) :flush! (fn []) :sleep-ms! (fn [_])}
          res (bus/run-plan! io (bus/plan [] [[:w 1 1 6]] [[:w 3 3 6]]))]
      (is (= "always" (:error res)))
      (is (= :body (:stage res)))
      (is (= ["always"] (:exit-errors res)))))
  (testing "remaining exit steps run after a failed exit step"
    (let [seen (atom [])
          io {:write-batch! (fn [w] (swap! seen conj w))
              :read! (fn [_ _] nil) :flush! (fn []) :sleep-ms! (fn [_])}
          res (bus/run-plan! io (bus/plan [] [] [[:r 1 6] [:w 3 3 6]]))]
      (is (= :exit (:stage res)))
      (is (= [[[3 3 6]]] @seen)))))

(deftest executor-flush-failure
  (let [[io _] (fake-io [] #{:flush})
        res (bus/run-plan! io (bus/plan [[:w 1 1 6]]))]
    (is (false? (:ok res)))
    (is (= :exit (:stage res)))))

(deftest executor-read-value-checks
  (let [[io _] (fake-io [300])
        res (bus/run-plan! io (bus/plan [[:r 1 6]]))]
    (is (false? (:ok res)))
    (is (re-find #"bad read" (:error res)))))

(deftest executor-setup-errors
  (testing "invalid plan sends nothing"
    (let [[io calls] (fake-io [])
          res (bus/run-plan! io {:enter [[:w 1 1]] :body [] :exit exit-steps})]
      (is (= :setup (:stage res)))
      (is (false? (:ok res)))
      (is (= [] @calls))))
  (testing "missing io fn"
    (let [[io calls] (fake-io [])
          res (bus/run-plan! (dissoc io :read!) (bus/plan [[:w 1 1 6]]))]
      (is (= :setup (:stage res)))
      (is (re-find #":read!" (:error res)))
      (is (= [] @calls))))
  (testing "bad base sends nothing"
    (let [[io calls] (fake-io [])
          res (bus/run-plan! io (bus/plan [[:w 1 1 6]]) {:base 0x10})]
      (is (= :setup (:stage res)))
      (is (= [] @calls))))
  (testing ":delay! is needed only for :cyc plans"
    (let [[io _] (fake-io [])
          io (dissoc io :delay!)]
      (is (:ok (bus/run-plan! io (bus/plan [[:w 1 1 6]]))))
      (let [res (bus/run-plan! io (bus/plan [[:cyc 4]]))]
        (is (= :setup (:stage res)))
        (is (re-find #"delay" (:error res)))))))

(deftest executor-empty-plan
  (let [[io calls] (fake-io [])]
    (is (= {:ok true :reads [] :by-tag {}} (bus/run-plan! io {})))
    (is (= [[:flush]] @calls))))

;;; lock

(deftest lock-busy
  (let [started (promise)
        release (promise)
        [io1 _] (fake-io [])
        io1     (assoc io1 :write-batch! (fn [_] (deliver started true) @release))
        t       (future (bus/run-plan! io1 (bus/plan [[:w 1 1 6]])))
        _       (deref started 2000 nil)
        [io2 calls2] (fake-io [])]
    (try
      (is (true? (bus/busy?)))
      (is (= {:ok false :error :busy} (select-keys (bus/try-run-plan! io2 (bus/plan [[:w 2 2 6]]))
                                                   [:ok :error])))
      (is (= [] @calls2) "nothing sent while busy")
      (finally (deliver release true)))
    (is (true? (:ok @t)))
    (is (false? (bus/busy?)))
    (testing "free again"
      (is (:ok (bus/try-run-plan! io2 (bus/plan [[:w 2 2 6]])))))))

(deftest lock-blocking-sessions-do-not-interleave
  (let [log (atom [])
        mk  (fn [tag]
              {:write-batch! (fn [w] (swap! log conj [tag (ffirst w)]) (Thread/sleep 5))
               :read! (fn [_ _] 0) :flush! (fn []) :sleep-ms! (fn [_])})
        p   (bus/plan [[:w 1 1 6] [:r 1 6] [:w 2 2 6] [:r 2 6] [:w 3 3 6]])
        fs  (doall (for [tag [:a :b :c]] (future (bus/run-plan! (mk tag) p))))]
    (is (every? #(:ok @%) fs))
    (let [tags (map first @log)]
      (is (= (count tags) 9))
      (is (= tags (mapcat #(repeat 3 %) (distinct tags))) "each session writes contiguously"))))

(deftest lock-released-after-exception
  (let [io {:write-batch! (fn [_] (throw (ex-info "x" {})))
            :read! (fn [_ _] 0) :flush! (fn []) :sleep-ms! (fn [_])}]
    (bus/run-plan! io (bus/plan [[:w 1 1 6]]))
    (is (false? (bus/busy?)))))

(deftest lock-nested-call-refused
  (let [inner (atom nil)
        [io _] (fake-io [])
        io (assoc io :write-batch!
                  (fn [_] (reset! inner (bus/run-plan! io (bus/plan [[:w 1 1 6]])))))
        res (bus/run-plan! io (bus/plan [[:w 1 1 6]]))]
    (is (:ok res))
    (is (= :busy (:error @inner)))))

;;; gate

(deftest clone-chips-match-config-model
  (let [keys (set (map :key cm/chip-types))]
    (is (every? keys bus/clone-chips))
    (is (= #{:real :unknown :redipsid} (apply disj keys bus/clone-chips)))
    (is (every? keys bus/type-only-chips))))

(deftest type-only-chips-need-the-flag
  (with-redefs [bus/type-only-chips #{:future-chip}]
  (let [m {:chiptype :future-chip :need-confirmation false :mirrored false}]
    (is (= :unsupported-chip (:reason (bus/can-run? m))))
    (is (:ok (bus/can-run? (assoc m :type-only true))))
    (is (= :socket-disabled (:reason (bus/can-run? (assoc m :type-only true :enabled false)))))
    (is (= :redipsid (:reason (bus/can-run? {:chiptype :redipsid :type-only true})))))))

(def clone-ok {:chiptype :fpgasid :need-confirmation false :mirrored false})

(deftest gate-allows-clone-chips
  (doseq [c bus/clone-chips]
    (is (= {:ok true :reason :ok} (bus/can-run? (assoc clone-ok :chiptype c))) (str c))))

(deftest gate-refusals
  (testing "chip type"
    (is (= {:ok false :reason :no-chip} (bus/can-run? (dissoc clone-ok :chiptype))))
    (is (= {:ok false :reason :no-chip} (bus/can-run? (assoc clone-ok :chiptype nil))))
    (is (= {:ok false :reason :real} (bus/can-run? (assoc clone-ok :chiptype :real))))
    (is (= {:ok false :reason :unknown} (bus/can-run? (assoc clone-ok :chiptype :unknown))))
    (is (= {:ok false :reason :redipsid} (bus/can-run? (assoc clone-ok :chiptype :redipsid))))
    (is (= :unsupported-chip (:reason (bus/can-run? (assoc clone-ok :chiptype :swinsid))))))
  (testing "config state"
    (is (= {:ok false :reason :need-confirmation}
           (bus/can-run? (assoc clone-ok :need-confirmation true))))
    (is (= {:ok false :reason :config-unacknowledged}
           (bus/can-run? (assoc clone-ok :config-unacknowledged true))))
    (is (= {:ok false :reason :mirrored} (bus/can-run? (assoc clone-ok :mirrored true)))))
  (testing "socket state"
    (is (= :socket-disabled (:reason (bus/can-run? (assoc clone-ok :enabled false)))))
    (is (= :no-dualsid (:reason (bus/can-run? (assoc clone-ok :sid 2 :dualsid false)))))
    (is (:ok (bus/can-run? (assoc clone-ok :sid 2 :dualsid true))))
    (is (:ok (bus/can-run? (assoc clone-ok :sid 1 :dualsid false)))))
  (testing "chip refusal wins over config state"
    (is (= :real (:reason (bus/can-run? {:chiptype :real :mirrored true :need-confirmation true}))))))

(deftest gate-from-config
  (let [cfg {:socket-one {:chiptype :armsid :enabled true :dualsid false}
             :socket-two {:chiptype :real :enabled true :dualsid false}
             :need-confirmation false :mirrored false}]
    (is (:ok (bus/can-run? (bus/gate-input cfg :socket-one))))
    (is (= :real (:reason (bus/can-run? (bus/gate-input cfg :socket-two)))))
    (is (= :mirrored (:reason (bus/can-run? (bus/gate-input (assoc cfg :mirrored true) :socket-one)))))
    (is (= :need-confirmation
           (:reason (bus/can-run? (bus/gate-input (assoc cfg :need-confirmation true) :socket-one)))))
    (is (= :no-dualsid (:reason (bus/can-run? (bus/gate-input cfg :socket-one 2)))))))

(deftest reason-texts
  (doseq [r [:ok :no-chip :real :unknown :redipsid :unsupported-chip :need-confirmation
             :config-unacknowledged :mirrored :socket-disabled :no-dualsid :busy]]
    (is (and (string? (bus/reason->text r)) (seq (bus/reason->text r))) (str r)))
  (is (string? (bus/reason->text :something-new)))
  (is (string? (bus/reason->text nil))))
