(ns usbsid.ui.sections.midi-patches-test
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.midi.patch :as pt]
   [usbsid.state :as state]
   [usbsid.ui.sections.midi :as m]
   [usbsid.ui.sections.midi-ccmap :as cc]
   [usbsid.ui.sections.midi-patches :as p]))

(use-fixtures :each
  (fn [t] (reset! state/*state state/initial-state) (t)
    (reset! state/*state state/initial-state)))

(def on-cfg {:midi {:enabled true}})
(def conn {:status :connected :fw-version "v0.9.1"})

(defn- all-nodes [x]
  (tree-seq coll? seq x))

(deftest tabs-and-kinds
  (is (= [:state :ccmap :patches] (map :key cc/tabs)))
  (is (contains? m/tab-hovers :patches))
  (is (= :fmopl (p/label->kind "FM OPL")))
  (is (nil? (p/label->kind "x")))
  (is (= 5 (p/parse-index "5")))
  (is (nil? (p/parse-index "x")))
  (is (= 32 (count (p/slot-items :sid))))
  (is (= 16 (count (p/slot-items :arp))))
  (is (= ["1" "16"] [(:label (first p/channel-items)) (:label (last p/channel-items))]))
  (is (= [true true false] (map p/capture? [:sid :fmopl :arp]))))

(deftest field-defs-and-defaults
  (is (= (count pt/sid-fields) (count (p/field-defs :sid))))
  (is (= (count pt/fmopl-fields) (count (p/field-defs :fmopl))))
  (is (= 18 (count (p/field-defs :arp))))
  (is (= "FILTER CUTOFF" (:label (some #(when (= :filter-cutoff (:key %)) %) (p/field-defs :sid)))))
  (doseq [k [:sid :fmopl :arp]]
    (is (nil? (pt/validate-data k (p/default-data k))) (name k))
    (is (= {:data (p/default-data k)}
           (p/parse-form k (p/data->texts k (p/default-data k)))))))

(deftest parse-texts
  (is (= 12 (p/parse-int-text " 12 ")))
  (is (= -5 (p/parse-int-text "-5")))
  (is (= 255 (p/parse-int-text "$FF")))
  (is (= 16 (p/parse-int-text "0x10")))
  (is (every? nil? (map p/parse-int-text ["" nil "1x" "1.5" "--1" "$" "99999999999"]))))

(deftest parse-form-errors
  (let [texts (p/data->texts :sid (p/default-data :sid))]
    (testing "bad number and range, per field"
      (let [r (p/parse-form :sid (assoc texts :resonance "x" :filter-cutoff "2048"))]
        (is (= {:resonance :bad-number :filter-cutoff :out-of-range} (:errors r)))))
    (testing "valid edit"
      (is (= 2047 (get-in (p/parse-form :sid (assoc texts :filter-cutoff "2047")) [:data :filter-cutoff])))))
  (testing "arp loop start must stay below the step count"
    (let [t (p/data->texts :arp (p/default-data :arp))]
      (is (= {:errors {:loop-start :loop-not-below-steps}}
             (p/parse-form :arp (assoc t :step-count "4" :loop-start "4"))))
      (is (= [0 0 -3 0] (subvec (:offsets (:data (p/parse-form :arp (assoc t :offset-2 "-3" :step-count "4" :loop-start "1")))) 0 4)))
      (is (= {:errors {:offset-0 :out-of-range}} (p/parse-form :arp (assoc t :offset-0 "128"))))))
  (is (every? string? (map #(p/error-text {:min 0 :max 9} %) [:bad-number :out-of-range :loop-not-below-steps :x]))))

(deftest form-state
  (let [data (assoc (p/default-data :sid) :resonance 7)
        m0   (p/with-data {} :sid 3 data "ok")]
    (is (= "7" (get (p/form-texts :sid (:patch-data m0) {}) :resonance)))
    (is (= data (get-in m0 [:patch-bank :sid 3])))
    (testing "edit overrides, clears its error"
      (let [m1 (-> m0 (p/with-errors {:resonance :bad-number} "x") (p/with-edit :resonance "9"))]
        (is (= "9" (get (p/form-texts :sid (:patch-data m1) (:patch-edits m1)) :resonance)))
        (is (empty? (:patch-errors m1)))
        (is (= 9 (get-in (p/form-result m1) [:data :resonance])))))
    (testing "kind change resets the form and clamps the slot"
      (let [m1 (p/with-kind (assoc m0 :patch-slot 20) :arp)]
        (is (= :arp (:patch-kind m1)))
        (is (= 15 (:patch-slot m1)))
        (is (nil? (:patch-data m1)))
        (is (= data (get-in m1 [:patch-bank :sid 3])))))
    (testing "slot selection loads the bank only without edits"
      (is (= data (:patch-data (p/with-slot {:patch-bank {:sid {5 data}}} 5))))
      (is (nil? (:patch-data (p/with-slot {:patch-bank {:sid {5 data}} :patch-edits {:a "1"}} 5))))
      (is (= 6 (:patch-slot (p/with-slot {} 6)))))))

(deftest result-reducers
  (let [d (p/default-data :fmopl)]
    (is (= d (:patch-data (p/read-done {:patch-kind :fmopl} :fmopl 2 {:index 2 :data d}))))
    (is (re-find #"no reply" (:patch-msg (p/read-done {} :sid 2 {:error :no-reply}))))
    (is (re-find #"RAM" (:patch-msg (p/write-done {} :sid 1 {:ok true :data d}))))
    (is (re-find #"did not keep" (:patch-msg (p/write-done {} :sid 1 {:error :refused-by-board}))))
    (is (re-find #"Channel 3" (:patch-msg (p/capture-done {} :sid 2 0 {:ok true :data d}))))
    (is (re-find #"boom" (:patch-msg (p/read-done {} :sid 0 {:error :exception :message "boom"}))))
    (is (re-find #"slot 7" (:patch-msg (p/read-all-done {} :sid {:error :read-failed :index 7}))))
    (let [m (p/read-all-done {:patch-slot 1} :fmopl {:entries {0 d 1 d}})]
      (is (re-find #"2 slots" (:patch-msg m)))
      (is (= d (:patch-data m)))
      (is (= #{0 1} (set (keys (get-in m [:patch-bank :fmopl]))))))
    (is (re-find #"Wrote 3" (:patch-msg (p/imported-done {} {:ok 3}))))
    (is (re-find #"Stopped at sid slot 4" (:patch-msg (p/imported-done {} {:error :no-reply :at 4 :kind :sid}))))))

(deftest file-results
  (let [d (p/default-data :arp)
        m (p/file-loaded {:patch-kind :sid :patch-slot 20} "a.json" {:kind :arp :data d})]
    (is (= :arp (:patch-kind m)))
    (is (= 15 (:patch-slot m)))
    (is (= d (:patch-data m))))
  (is (re-find #"not valid JSON" (:patch-msg (p/file-loaded {} "a" {:error :bad-json}))))
  (let [d (p/default-data :sid)
        r {:items [{:kind :sid :index 2 :data d} {:kind :arp :index 1 :data (p/default-data :arp)}] :skipped 1}
        m (p/syx-imported {} "b.syx" r)]
    (is (= :sid (:patch-kind m)))
    (is (= 2 (:patch-slot m)))
    (is (= 2 (count (get-in m [:patch-import :items]))))
    (is (re-find #"2 patches \(1 arp, 1 sid\), 1 frames skipped" (get-in m [:patch-import :summary])))
    (is (some? (get-in m [:patch-bank :arp 1]))))
  (is (re-find #"no patch frames" (:patch-msg (p/syx-imported {} "c" {:error :no-patch-frames})))))

(deftest export-items-overlay
  (let [d (p/default-data :sid)
        m {:patch-kind :sid :patch-slot 1 :patch-bank {:sid {0 d 1 d}}
           :patch-data d :patch-edits {:resonance "5"}}
        r (p/export-items m)]
    (is (= [0 1] (map :index (:items r))))
    (is (= 5 (:resonance (:data (second (:items r)))))))
  (is (= [:bad-number] (vals (:errors (p/export-items {:patch-edits {:resonance "x"}}))))))

(defn- text-of [children]
  (set (keep :text (filter map? (all-nodes children)))))

(deftest view-tab
  (let [d (m/midi-section {:config on-cfg :connection conn
                           :midi-ui {:tab :patches :port-state :open
                                     :ports [{:label "USBSID"}] :port-label "USBSID"}})
        ts (text-of (:children d))]
    (is (= :v-box (:fx/type d)))
    (is (every? some? (:children d)))
    (is (not (contains? ts "MIDI STATE")))
    (is (contains? ts "PATCH LIBRARY"))
    (doseq [b ["READ SLOT" "READ ALL" "WRITE SLOT (RAM)" "CAPTURE" "SAVE FILE" "LOAD FILE"
               "EXPORT SYX" "IMPORT SYX"]]
      (is (contains? ts b) b)))
  (testing "arp has no capture, shows loop and count fields"
    (let [ts (text-of (:children (m/midi-section
                                  {:config on-cfg :connection conn
                                   :midi-ui {:tab :patches :port-state :open :patch-kind :arp}})))]
      (is (not (contains? ts "CAPTURE")))
      (is (contains? ts "LOOP START"))
      (is (contains? ts "STEP COUNT"))))
  (testing "blocked tab disables board buttons and shows the reason"
    (let [d (m/midi-section {:config on-cfg :connection conn
                             :midi-ui {:tab :patches :port-state :missing}})
          btns (filter #(and (map? %) (= :button (:fx/type %))) (all-nodes (:children d)))
          by   (into {} (map (juxt :text :disable)) btns)]
      (is (some #(some #{"c64-warning-text"} (flatten [(:style-class %)])) (filter map? (all-nodes (:children d)))))
      (is (true? (get by "READ SLOT")))
      (is (false? (get by "SAVE FILE")))))
  (testing "errors render next to the field"
    (let [d (m/midi-section {:config on-cfg :connection conn
                             :midi-ui {:tab :patches :port-state :open
                                       :patch-errors {:resonance :bad-number}}})]
      (is (some #(and (string? %) (string/includes? % "must be a number"))
                (map :text (filter map? (all-nodes (:children d))))))))
  (testing "busy disables every button"
    (let [d (m/midi-section {:config on-cfg :connection conn
                             :midi-ui {:tab :patches :port-state :open :busy true}})
          btns (filter #(and (map? %) (= :button (:fx/type %))) (all-nodes (:children d)))
          by   (into {} (map (juxt :text :disable)) btns)]
      (is (every? true? (map by ["READ SLOT" "WRITE SLOT (RAM)" "SAVE FILE" "IMPORT SYX"]))))))
