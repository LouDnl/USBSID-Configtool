(ns usbsid.sid.fpgasid-ui-test
  "FPGASID section description and event handlers with a stubbed driver"
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.chip :as chip]
   [usbsid.sid.fpgasid :as legacy]
   [usbsid.state :as state]
   [usbsid.ui.dialogs :as dialogs]
   [usbsid.ui.sections.fpgasid :as view]))

(use-fixtures :each
  (fn [f]
    (reset! state/*state state/initial-state)
    (f)
    (reset! state/*state state/initial-state)))

(def caps-ok
  {:ok true :status 0 :chip :fpgasid :chip-type 5
   :sid-types [:mos8580 :mos6581] :variants-8580 1 :variants-6581 1
   :persistence :volatile :flags #{:sid-ok :set-type :read-type}})

(defn- setup! []
  (swap! state/*state assoc
         :connection {:status :connected :fw-version "0.9.1" :features 0x00
                      :chipone :real :chiptwo :fpgasid}
         :config {:need-confirmation false :mirrored false
                  :socket-one {:chiptype :real :enabled true :dualsid false
                               :sid1 {:type :mos6581 :addr 0x00}}
                  :socket-two {:chiptype :fpgasid :enabled true :dualsid false
                               :sid1 {:type :mos6581 :addr 0x20}}}
         :clone-ui {:socket-two {:chip :fpgasid :caps {1 caps-ok}}}))

(defn- ui [& path] (get-in @state/*state (into [:clone-ui :socket-two] path)))

(defn- chip-sim
  "Return `[run calls chip]`: `run` stands for `driver/run-clone-plan!` on a
  register model with FPGA revision `rev`."
  [rev & {:keys [stuck]}]
  (let [regs  (atom {1 {0x1C 0x00 0x1E 0x09 0x1F 0xC5}
                     2 {0x1C 0x00 0x1E 0x00 0x1F 0x00}})
        calls (atom [])
        mode  (atom nil)
        lo    (atom 0)
        io    {:write-batch!
               (fn [ws]
                 (doseq [[a v _] ws
                         :let [off (- a 0x20)]]
                   (swap! calls conj [:w off v])
                   (case off
                     0x19 (reset! lo v)
                     0x1A (reset! mode (get {[0xEE 0xAB] :diag [0x80 0x65] 1 [0x82 0x65] 2}
                                            [@lo v]))
                     (when-not (= off stuck)
                       (swap! regs assoc-in [@mode off] v)))))
               :read!
               (fn [a _]
                 (let [off (- a 0x20)]
                   (if (= :diag @mode)
                     (case off 0x00 0x1D, 0x01 0xF5, 0x03 rev, 0)
                     (get-in @regs [@mode off]))))
               :flush!    (fn [] nil)
               :sleep-ms! (fn [_] nil)}
        run   (fn [c socket sid plan & _]
                (swap! calls conj [:plan c socket sid])
                (future (bus/run-plan! io plan {:base 0x20})))]
    [run calls regs]))

(defn- event! [type & {:as more}]
  (some-> (events/handle (merge {:event/type type :section :fpgasid :socket :socket-two} more))
          deref))

(defn- stage! [sid item value]
  (events/handle {:event/type :fpgasid-stage :socket :socket-two :sid sid
                  :item item :fx/event value}))

(defn- plans [calls] (vec (filter #(= :plan (first %)) @calls)))

(defn- nodes [d] (filter map? (tree-seq coll? seq d)))
(defn- button [d text] (first (filter #(= text (:text %)) (nodes d))))
(defn- texts [d] (keep :text (nodes d)))

(defn- section []
  (let [s @state/*state]
    (view/fpgasid-section {:config (:config s) :connection (:connection s)
                           :clone-ui (:clone-ui s)})))

;;; Read

(deftest read-loads-diag-and-both-sids
  (setup!)
  (let [[run calls] (chip-sim 10)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :fpgasid-read))
    (testing "every session targets SID 1 of the selected socket"
      (is (= (repeat 3 [:plan :fpgasid 2 1]) (plans calls)))))
  (is (= 10 (ui :values :diag :fpga-rev)))
  (is (= {0x1C 0 0x1E 0x09 0x1F 0xC5} (ui :values :raw 1)))
  (is (= {0x1C 0 0x1E 0 0x1F 0} (ui :values :raw 2)))
  (is (= "FPGASID read." (ui :msg)))
  (is (false? (ui :busy))))

(deftest read-names-every-plan
  (setup!)
  (let [[run] (chip-sim 10)
        labels (atom [])]
    (with-redefs [driver/run-clone-plan! (fn [c s n plan & more]
                                           (swap! labels conj (:label plan))
                                           (apply run c s n plan more))]
      (event! :fpgasid-read))
    (is (= ["reading FPGASID diagnostics and stored slots"
            "reading FPGASID SID 1 registers"
            "reading FPGASID SID 2 registers"]
           @labels))))

(deftest read-below-revision-7-skips-sid2
  (setup!)
  (let [[run calls] (chip-sim 6)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :fpgasid-read))
    (is (= 2 (count (plans calls))))
    (is (not-any? #{[:w 0x19 0x82]} @calls)))
  (is (= [1] (keys (ui :values :raw))))
  (is (re-find #"revision 7" (ui :msg)))
  (is (some #(re-find #"SID 2 settings need" %) (texts (section)))))

(deftest read-failure-drops-the-values
  (setup!)
  (state/clone-ui-assoc! :socket-two :values {:old true})
  (with-redefs [driver/run-clone-plan! (fn [& _] (future {:ok false :message "The bus is busy"}))]
    (event! :fpgasid-read))
  (is (nil? (ui :values)))
  (is (= "Read failed: The bus is busy" (ui :msg)))
  (is (false? (ui :busy))))

(deftest read-refused-without-io
  (setup!)
  (state/clone-ui-assoc! :socket-one :busy true)
  (let [n (atom 0)]
    (with-redefs [driver/run-clone-plan! (fn [& _] (swap! n inc) (future {:ok true}))]
      (is (nil? (events/handle {:event/type :fpgasid-read :socket :socket-two})))
      (state/clone-ui-assoc! :socket-one :busy false)
      (swap! state/*state assoc-in [:connection :status] :disconnected)
      (is (nil? (events/handle {:event/type :fpgasid-read :socket :socket-two}))))
    (is (zero? @n))))

;;; Stage and apply

(defn- read! [run]
  (with-redefs [driver/run-clone-plan! run]
    (event! :fpgasid-read)))

(deftest stage-and-revert
  (setup!)
  (stage! 1 :extin "Analog")
  (stage! 1 :filter-bias -2.6)
  (stage! 1 :filter "6581")
  (stage! 2 :output-mode "Two signals")
  (is (= {1 {:extin 0 :filter-bias -3}} (ui :staged)))
  (events/handle {:event/type :fpgasid-revert :socket :socket-two})
  (is (nil? (ui :staged))))

(deftest apply-writes-and-verifies
  (setup!)
  (let [[run calls regs] (chip-sim 10)]
    (read! run)
    (stage! 1 :voices ". . 3")
    (stage! 1 :digifix -1)
    (stage! 2 :extin "Digifix")
    (reset! calls [])
    (with-redefs [driver/run-clone-plan! run]
      (event! :fpgasid-apply))
    (testing "read and write session per SID, SID 1 first, gate SID 1"
      (is (= (repeat 4 [:plan :fpgasid 2 1]) (plans calls)))
      (is (= [0x80 0x80 0x82 0x82]
             (vec (for [[k r v] @calls :when (and (= k :w) (= r 0x19) (#{0x80 0x82} v))] v)))))
    (is (= 0x39 (get-in @regs [1 0x1E])))
    (is (= 0xC0 (get-in @regs [2 0x1F]))))
  (is (= 0x39 (ui :values :raw 1 0x1E)))
  (is (= -1 (ui :values :digifix 1)))
  (is (empty? (ui :staged)))
  (is (re-find #"SID 1 applied, Digifix value unverified" (ui :msg)))
  (is (re-find #"SID 2 applied and verified" (ui :msg)))
  (is (false? (ui :busy))))

(deftest apply-mismatch-stops-and-keeps-staged
  (setup!)
  (let [[run calls] (chip-sim 10 :stuck 0x1E)]
    (read! run)
    (stage! 1 :voices ". . 3")
    (stage! 2 :extin "Digifix")
    (reset! calls [])
    (with-redefs [driver/run-clone-plan! run]
      (event! :fpgasid-apply))
    (is (= 2 (count (plans calls)))))
  (is (= {1 {:voices 3} 2 {:extin 3}} (ui :staged)))
  (is (= 0x09 (ui :values :raw 1 0x1E)))
  (is (= "SID 1 readback differs: $1E wrote $39, read $09." (ui :msg))))

(deftest apply-without-changes-sends-nothing
  (setup!)
  (let [[run calls] (chip-sim 10)]
    (read! run)
    (stage! 1 :voices "All")
    (reset! calls [])
    (with-redefs [driver/run-clone-plan! run]
      (is (nil? (event! :fpgasid-apply))))
    (is (empty? @calls)))
  (is (= "No changes." (ui :msg))))

;;; Type and sync

(deftest type-request-forgets-the-settings
  (setup!)
  (state/clone-ui-assoc! :socket-two :values {:x 1} :staged {1 {:voices 1}}
                         :type-staged {1 {:type :mos8580 :variant 0}})
  (with-redefs [driver/clone-set-sidtype! (fn [& _] (future {:ok true :status 0 :type 2}))
                driver/read-config!       (fn [] (future nil))]
    (event! :clone-set-type :sid 1))
  (is (nil? (ui :values)))
  (is (nil? (ui :staged))))

(deftest sync-covers-the-selected-socket-and-forgets-the-settings
  (setup!)
  (state/clone-ui-assoc! :socket-two :values {:x 1})
  (let [mask (atom nil) fut (atom nil)]
    (with-redefs [dialogs/confirm!    (fn [_ _ on-ok] (reset! fut (on-ok)))
                  driver/clone-sync!  (fn [m] (reset! mask m)
                                        (future {:ok true :status 0 :statuses [0xFF 0xFF 0 0xFF]}))
                  driver/read-config! (fn [] (future nil))]
      (events/handle {:event/type :clone-sync :section :fpgasid :socket :socket-two})
      @@fut)
    (is (= 2 @mask)))
  (is (nil? (ui :values))))

(deftest navigate-reads-caps-and-settings
  (setup!)
  (let [[run calls] (chip-sim 10)]
    (with-redefs [driver/clone-caps      (fn [_ _] caps-ok)
                  driver/run-clone-plan! run]
      (events/handle {:event/type :navigate :section :fpgasid})
      (loop [i 0] (when (and (< i 200) (ui :busy)) (Thread/sleep 10) (recur (inc i)))))
    (is (= (repeat 3 [:plan :fpgasid 2 1]) (plans calls)))
    (is (= {1 caps-ok} (ui :caps)))
    (is (= 10 (ui :values :diag :fpga-rev)))
    (is (= "FPGASID read." (ui :msg)))))

;;; View

(defn- rendering-without-io
  "Render the section with every board access replaced by a counter."
  []
  (let [io (atom 0)
        no (fn [& _] (swap! io inc) (throw (ex-info "device access in a view" {})))]
    (with-redefs [driver/run-clone-plan!    no
                  driver/clone-caps         no
                  driver/read-config!       no
                  driver/read-config-command no
                  chip/read-clone-chip      no
                  legacy/read-config        no]
      (let [d (section)]
        (dorun (tree-seq coll? seq d))
        (is (zero? @io))
        d))))

(deftest section-never-touches-the-board
  (testing "disconnected"
    (let [d (rendering-without-io)]
      (is (nil? (button d "READ")))))
  (testing "connected, nothing read"
    (setup!)
    (let [d (rendering-without-io)]
      (is (false? (:disable (button d "READ"))))
      (is (true? (:disable (button d "APPLY LIVE"))))
      (is (some #(re-find #"Press READ" %) (texts d)))))
  (testing "values read"
    (let [[run] (chip-sim 10)]
      (read! run))
    (let [d (rendering-without-io)
          t (set (texts d))]
      (is (every? t ["SID 1 LIVE SETTINGS" "SID 2 LIVE SETTINGS" "DIAGNOSTICS" "STORED SLOTS"]))
      (is (true? (:disable (button d "APPLY LIVE"))))))
  (testing "a staged change enables apply and marks the row"
    (stage! 1 :voices "None")
    (let [d (rendering-without-io)]
      (is (false? (:disable (button d "APPLY LIVE"))))
      (is (some #(re-find #"^Enabled voices \*" %) (texts d)))))
  (testing "busy disables every button"
    (state/clone-ui-assoc! :socket-two :busy true)
    (let [d (rendering-without-io)]
      (is (every? #(true? (:disable %))
                  (filter #(= :button (:fx/type %)) (nodes d)))))))

(deftest section-controls-send-events
  (setup!)
  (let [[run] (chip-sim 10)]
    (read! run))
  (let [d      (section)
        combos (filter #(= :fpgasid-stage (:event/type (:on-value-changed %))) (nodes d))]
    (is (seq combos))
    (is (= {:event/type :fpgasid-read :socket :socket-two :section :fpgasid}
           (:on-action (button d "READ"))))
    (testing "read only items and the quick type have no control"
      (is (not-any? #{:quick-type :filter :stereo-mode}
                    (map (comp :item :on-value-changed) combos))))))
