(ns usbsid.sid.fpgasid-plan-test
  "FPGASID decode, plan, guard and verify tests with a fake io"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.fpgasid-plan :as f]))

(defn- fake-io
  "Return `[io calls]`. `reads` is a seq of values returned by `:read!`."
  [reads]
  (let [calls (atom [])
        q     (atom (seq reads))]
    [{:write-batch! (fn [w] (swap! calls conj [:write w]))
      :read!        (fn [a _]
                      (swap! calls conj [:read a])
                      (let [v (first @q)] (swap! q next) v))
      :flush!       (fn [] nil)
      :sleep-ms!    (fn [_] nil)
      :delay!       (fn [_] nil)}
     calls]))

(defn- steps [{:keys [enter body exit]}] (vec (concat enter body exit)))

(defn- writes [plan] (filterv #(= :w (first %)) (steps plan)))

(defn- config-writes
  "Writes to `$1c`..`$1f` as [reg value]."
  [plan]
  (vec (for [[_ r v] (writes plan) :when (<= 0x1C r 0x1F)] [r v])))

(def old {0x1E 0x09, 0x1F 0xC5})

(defn- plan-for [sid set old-regs]
  (f/write-plan 0x00 sid {:set set :old old-regs :fpga-rev 10}))

(defn- all-plans []
  (concat
   (for [base [0x00 0x20 0x40 0x60]
         p    [(f/probe-plan base) (f/diag-plan base)
               (f/read-plan base 1) (f/read-plan base 2 7)]]
     p)
   (for [sid [1 2]
         it  (f/sid-items sid)
         :when (f/writable? (:id it))
         v   (range (first (:range it)) (inc (second (:range it))))]
     (plan-for sid {(:id it) v} {0x1E 0x09, 0x1F 0xC5}))))

(defn- refused [thunk]
  (try (thunk) nil
       (catch clojure.lang.ExceptionInfo e
         (when (:refused (ex-data e)) (:reason (ex-data e))))))

;;; Items

(deftest items-per-sid
  (is (= #{:output-mode :stereo-mode}
         (set (remove (set (map :id (f/sid-items 2))) (map :id (f/sid-items 1))))))
  (is (not-any? f/writable? [:quick-type :filter :stereo-mode :nope]))
  (is (= "All" (f/value-label :voices 0)))
  (is (= "None" (f/value-label :voices 7)))
  (is (= "-" (f/value-label :voices nil)))
  (is (= "-3" (f/value-label :filter-bias -3))))

(deftest decode-registers
  (let [v (f/decode-raw 1 {0x1C 0x0D, 0x1E 0xB9, 0x1F 0xDF})]
    (is (= -3 (:filter-bias v)))
    (is (= 3 (:voices v)))
    (is (= 1 (:led-off v)))
    (is (= 1 (:output-mode v)))
    (is (= 1 (:stereo-mode v)))
    (is (= [1 1 1 1 1 3] (mapv v [:filter :crunchy-dac :mixed-wave :reg-delay :readback :extin])))
    (is (not (contains? v :digifix))))
  (is (= 7 (:filter-bias (f/decode-raw 1 {0x1C 0x07}))))
  (is (= -8 (:filter-bias (f/decode-raw 1 {0x1C 0xF8}))))
  (is (not (contains? (f/decode-raw 2 {0x1E 0x09}) :output-mode))))

(deftest encode-values
  (doseq [[v b] [[-3 0x0D] [7 0x07] [-8 0x08]]]
    (is (= b (f/encode-item (f/item :filter-bias) 0 v))))
  (doseq [[v b] [[-128 0x80] [127 0x7F] [-1 0xFF]]]
    (is (= b (f/encode-item (f/item :digifix) 0 v)))))

(deftest input-values
  (is (= 3 (f/coerce-input :extin "Digifix")))
  (is (= -3 (f/coerce-input :filter-bias -2.6)))
  (is (nil? (f/coerce-input :extin "nope")))
  (is (nil? (f/coerce-input :filter-bias "1")))
  (is (nil? (f/coerce-input :nope 1)))
  (is (some? (f/value-error 1 :filter 0)))
  (is (some? (f/value-error 2 :output-mode 0)))
  (is (some? (f/value-error 1 :digifix 128)))
  (is (nil? (f/value-error 1 :digifix -128)))
  (is (= [0 1 2 3] (for [b [0 1] a [0 1]] (f/leds-value a b)))))

;;; Read modify write

(deftest mode-register-bytes
  (doseq [[set before after] [[{:extin 3} 0x40 0xC0]
                              [{:readback 1} 0xFF 0xDF]
                              [{:crunchy-dac 0} 0xFF 0xFD]
                              [{:mixed-wave 0} 0xFF 0xFB]
                              [{:reg-delay 0} 0xFF 0xF7]]]
    (is (= {0x1F after} (f/planned-regs 1 {0x1F before} set)) (str set))))

(deftest stereo-register-bytes
  (is (= {0x1E 0x39} (f/planned-regs 1 {0x1E 0x09} {:voices 3})))
  (is (= {0x1E 0x09} (f/planned-regs 1 {0x1E 0x01} {:output-mode 1})))
  (is (= {0x1E 0x89} (f/planned-regs 1 {0x1E 0x09} {:led-off 1})))
  (is (= {0x1E 0x80} (f/planned-regs 2 {0x1E 0x00} {:led-off 1})))
  (testing "several items share one register byte"
    (is (= {0x1E 0xB1} (f/planned-regs 1 {0x1E 0x09} {:voices 3 :led-off 1 :output-mode 0})))))

(deftest planned-reg-refusals
  (is (= :value (refused #(f/planned-regs 1 old {:filter 0}))))
  (is (= :value (refused #(f/planned-regs 1 old {:stereo-mode 0}))))
  (is (= :value (refused #(f/planned-regs 1 old {:voices 8}))))
  (is (= :no-old (refused #(f/planned-regs 1 {} {:voices 1}))))
  (is (= {0x1C 0x0D 0x1D 0xFF} (f/planned-regs 1 {} {:filter-bias -3 :digifix -1}))))

;;; Plans

(deftest cookie-frames
  (let [frames (fn [base sid]
                 (->> (bus/merge-writes (concat (f/cookie-steps sid) f/leave-steps) base)
                      (mapcat second)
                      (mapv (fn [[a v _]] [a v]))))]
    (is (= [[0x19 0x80] [0x1A 0x65] [0x19 0] [0x1A 0]] (frames 0x00 1)))
    (is (= [[0x19 0x82] [0x1A 0x65] [0x19 0] [0x1A 0]] (frames 0x00 2)))
    (is (= [[0x39 0x80] [0x3A 0x65] [0x39 0] [0x3A 0]] (frames 0x20 1)))))

(deftest probe-reads
  (let [[io calls] (fake-io [0x1D 0xF5 0x0A])
        r (bus/run-plan! io (f/probe-plan 0x20) {:base 0x20})]
    (is (:ok r))
    (is (= 0x0A (get-in r [:by-tag :fpga-rev])))
    (is (= [0x20 0x21 0x23] (vec (for [[k a] @calls :when (= k :read)] a))))))

(deftest wrong-identifier-leaves
  (let [[io calls] (fake-io [0x00])
        r (bus/run-plan! io (f/read-plan 0x00 1))]
    (is (false? (:ok r)))
    (is (= :enter (:stage r)))
    (is (= [:write [[0x19 0 6] [0x1A 0 6]]] (last @calls)))
    (is (not-any? #(= [:write [[0x19 0x80 6] [0x1A 0x65 6]]] %) @calls))))

(deftest every-plan-is-safe
  (doseq [p (all-plans)]
    (is (nil? (f/check-plan p)))
    (is (nil? (bus/validate-plan p)))
    (is (= f/leave-steps (:exit p)))
    (is (not-any? (fn [[_ r v]] (or (and (= r 0x19) (= v 0xA5)) (and (= r 0x1A) (= v 0xF7))))
                  (writes p)))))

(deftest sid2-needs-the-revision
  (is (= :rev (refused #(f/read-plan 0x00 2 6))))
  (is (= :rev (refused #(f/read-plan 0x00 2))))
  (is (= :rev (refused #(f/write-plan 0x00 2 {:set {:voices 1} :old old :fpga-rev 6}))))
  (is (some? (f/read-plan 0x00 2 7)))
  (is (= :bad-sid (refused #(f/read-plan 0x00 3 10))))
  (is (= :base (refused #(f/read-plan 0x10 1))))
  (is (= :base (refused #(f/diag-plan nil)))))

(deftest write-order-and-guards
  (let [p (plan-for 1 {:digifix -1 :filter-bias -3 :extin 0 :voices 3} old)]
    (is (= [[0x1E 0x39] [0x1F 0x05] [0x1C 0x0D] [0x1D 0xFF]] (config-writes p)))
    (is (= [[:r 0x1E 4] [:expect 0x09] [:r 0x1F 4] [:expect 0xC5]]
           (vec (take 4 (:body p)))))
    (is (= [0x1E 0x1F 0x1C]
           (vec (for [[k r _ tag] (:body p) :when (and (= k :r) tag)] r))))))

(deftest write-refusals
  (is (= :empty (refused #(plan-for 1 {} old))))
  (is (string? (:error (f/try-write-plan 0x00 1 {:set {:voices 9} :old old}))))
  (is (= {0x1E 0x39} (:regs (f/try-write-plan 0x00 1 {:set {:voices 3} :old old})))))

(deftest guard-mismatch-writes-nothing
  (let [[io calls] (fake-io [0x1D 0xF5 0x0A 0x19])
        r (bus/run-plan! io (plan-for 1 {:voices 3} old))]
    (is (false? (:ok r)))
    (is (= :body (:stage r)))
    (is (not-any? (fn [[k w]] (and (= k :write) (some #(= 0x1E (first %)) w))) @calls))
    (is (= [:write [[0x19 0 6] [0x1A 0 6]]] (last @calls)))))

(deftest guard-refuses-crafted-plans
  (let [plan (fn [body] {:enter [] :body body :exit f/leave-steps})
        cfg  (f/cookie-steps 1)]
    (is (re-find #"flash mode" (f/check-plan (plan [[:w 0x19 0xA5 6] [:w 0x1A 0xF7 6]]))))
    (is (re-find #"flash mode" (f/check-plan (plan [[:w 0x19 0x80 6] [:w 0x1A 0xF7 6]]))))
    (is (re-find #"whitelist" (f/check-plan (plan [[:w 0x19 0x81 6]]))))
    (is (re-find #"outside config" (f/check-plan (plan [[:w 0x1C 0 6]]))))
    (is (re-find #"read \$00" (f/check-plan (plan (conj cfg [:r 0x00 4])))))
    (testing "stereo bits and the filter bit stay"
      (is (some? (f/check-plan (plan (into cfg [[:r 0x1E 4] [:expect 0x09] [:w 0x1E 0x08 6]])))))
      (is (some? (f/check-plan (plan (into cfg [[:r 0x1F 4] [:expect 0xC5] [:w 0x1F 0xC4 6]])))))
      (is (some? (f/check-plan (plan (conj cfg [:w 0x1E 0x09 6]))))))
    (is (re-find #"exit" (f/check-plan {:enter [] :body [] :exit []})))))

;;; Diagnostics

(def diag-values
  {0x02 5, 0x03 10, 0x0D 20, 0x0E 3,
   0x04 0x80, 0x05 0x98, 0x06 2, 0x07 0x14, 0x08 0x89, 0x09 0xFF, 0x0A 0x65, 0x0B 0,
   0x0F 0x52, 0x10 0x14, 0x11 0x01, 0x12 0xDF, 0x13 0x65, 0x14 0x00,
   0x15 0x52, 0x16 0x00, 0x17 0x00, 0x18 0, 0x19 0, 0x1A 0,
   0x1B 1, 0x1C 2, 0x1D 3, 0x1E 4})

(defn- diag-reads
  "Read values in the order of the diag plan."
  []
  (vec (for [[k r] (:body (f/diag-plan 0x00)) :when (= k :r)]
         (case r 0x00 0x1D, 0x01 0xF5, 0x0C 81, (get diag-values r)))))

(deftest diag-session
  (let [[io calls] (fake-io (diag-reads))
        r (bus/run-plan! io (f/diag-plan 0x00))
        d (f/decode-diag (:by-tag r))]
    (is (:ok r))
    (is (= [5 10 20 3] ((juxt :cpld :fpga-rev :pca :select-pins) d)))
    (is (= "8098021489FF6500" (:unique-id d)))
    (is (< (abs (- 1.0125 (:clock-us d))) 1e-9))
    (is (= {:a 1 :b 2} (:index d)))
    (is (= {:a 3 :b 4} (:bias d)))
    (is (= [0x52 0x14 0x01] (get-in d [:stored :a 1 :raw])))
    (is (= 82 (get-in d [:stored :a 1 :values :digifix])))
    (is (= 4 (get-in d [:stored :a 1 :values :stereo-mode])))
    (is (= 1 (get-in d [:stored :a 1 :values :filter])))
    (is (= -33 (get-in d [:stored :a 2 :values :digifix])))
    (is (not (contains? (get-in d [:stored :a 2 :values]) :stereo-mode)))
    (is (= #{[:a 1] [:a 2] [:b 1] [:b 2]}
           (set (for [[s m] (:stored d) sid (keys m)] [s sid]))))
    (testing "diag mode is the only cookie written"
      (is (= #{0x00 0xEE 0xAB}
             (set (for [[k w] @calls :when (= k :write) [_ v] w] v)))))))

(deftest diag-incomplete
  (is (nil? (f/decode-diag {})))
  (is (nil? (f/decode-diag {[:diag 0x02] 1}))))

;;; Verify and staged changes

(deftest verify-readback
  (is (= {:ok true :mismatches [] :unverified []}
         (f/verify-write {[:post 0x1E] 0x39} {0x1E 0x39})))
  (is (:ok (f/verify-write {[:post 0x1C] 0xFD} {0x1C 0x0D})))
  (is (= [{:reg 0x1F :wrote 0xC0 :read 0xC1}]
         (:mismatches (f/verify-write {[:post 0x1F] 0xC1} {0x1F 0xC0}))))
  (is (false? (:ok (f/verify-write {} {0x1C 0x0D}))))
  (is (= {:ok true :mismatches [] :unverified [:digifix]}
         (f/verify-write {} {0x1D 0xFF}))))

(deftest staged-changes
  (let [raw (f/decode-raw 1 old)]
    (is (= {:voices 3 :digifix 0}
           (f/changed-set {:voices 3 :led-off 0 :digifix 0 :filter 0} raw))))
  (is (= {1 {:voices 3}}
         (f/pending {1 {:voices 3} 2 {:voices 1}} {1 old})))
  (is (= {} (f/pending {1 {:voices 0}} {1 old})))
  (is (= {} (f/pending nil nil))))
