(ns usbsid.ui.sections.midi-ccmap-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.midi.session :as session]
   [usbsid.state :as state]
   [usbsid.ui.sections.midi :as m]
   [usbsid.ui.sections.midi-ccmap :as c]))

(use-fixtures :each
  (fn [t] (reset! state/*state state/initial-state) (t)
    (reset! state/*state state/initial-state)))

(def entries (into (sorted-map) (map (fn [i] [i (when (< i 4) (+ 10 i))])) (range 64)))
(def on-cfg {:midi {:enabled true}})

(deftest row-model
  (let [rs (c/rows entries {2 "99" 3 "x"} {2 :refused-by-board})]
    (is (= 52 (count rs)))
    (is (= {:id 0 :name "NOTE" :value 10 :text "10" :dirty? false :status nil} (first rs)))
    (is (= "99" (:text (nth rs 2))))
    (is (true? (:dirty? (nth rs 2))))
    (is (= :refused-by-board (:status (nth rs 2))))
    (is (= "" (:text (nth rs 10))))
    (is (nil? (:value (nth rs 10)))))
  (let [fx (c/fixed-rows entries)]
    (is (= (range 52 64) (map :id fx)))
    (is (= 12 (count fx)))))

(deftest parse-cc-text
  (is (= {:number nil} (c/parse-cc "")))
  (is (= {:number nil} (c/parse-cc "  ")))
  (is (= {:number nil} (c/parse-cc nil)))
  (is (= {:number 74} (c/parse-cc " 74 ")))
  (is (= {:error :bad-number} (c/parse-cc "-1")))
  (is (= {:error :bad-number} (c/parse-cc "7x")))
  (is (= {:error :bad-number} (c/parse-cc "1234"))))

(deftest status-texts
  (is (nil? (c/status-text nil)))
  (is (= "refused by board" (c/status-text :refused-by-board)))
  (is (every? string? (map c/status-text
                           [:ok :no-reply :read-failed :bad-number :reserved-number
                            :duplicate :fixed-id :bad-id :not-implemented :other])))
  (testing "warning note"
    (is (= "note: standard MIDI CC" (c/row-note {:text "64"})))
    (is (nil? (c/row-note {:text "74"})))
    (is (= "refused by board" (c/row-note {:text "64" :status :refused-by-board}))))
  (is (= ["open" "busy" "missing" "unavailable" "closed"]
         (map c/port-state-text [:open :busy :missing :unavailable nil]))))

(deftest blocked-selection
  (testing "usable"
    (is (nil? (c/blocked-text {:port-state :open} on-cfg))))
  (testing "port problems win"
    (is (re-find #"busy" (c/blocked-text {:port-state :busy} on-cfg)))
    (is (re-find #"No USBSID" (c/blocked-text {:port-state :missing} on-cfg)))
    (is (re-find #"unavailable: boom" (c/blocked-text {:port-state :unavailable :port-message "boom"} on-cfg))))
  (testing "backend reasons"
    (is (re-find #"disabled" (c/blocked-text {:port-state :open} {:midi {:enabled false}})))
    (is (re-find #"REFRESH" (c/blocked-text nil on-cfg)))
    (is (string? (c/blocked-text nil {})))))

(deftest preset-texts
  (is (= "Preset a.json: 2 ids assigned." (c/preset-summary {:file "a.json" :plan {0 1 1 2}})))
  (is (nil? (c/preset-summary nil)))
  (is (re-find #"ZZ" (c/preset-error-text {:error :unknown-name :name "ZZ"})))
  (is (every? string? (map #(c/preset-error-text {:error %})
                           [:bad-json :not-a-preset :illegal-number :duplicate :x]))))

(deftest section-ccmap-tab
  (let [conn {:status :connected :fw-version "v0.9.1"}
        d    (m/midi-section {:config on-cfg :connection conn
                              :midi-ui {:tab :ccmap :port-state :open :entries entries
                                        :ports [{:label "USBSID"}] :port-label "USBSID"}})]
    (is (= :v-box (:fx/type d)))
    (is (every? some? (:children d)))
    (is (not-any? #(= "MIDI STATE" (:text %)) (:children d)))
    (is (some #(= "CC MAP" (:text %)) (:children d))))
  (testing "blocked tab shows the reason, no rows"
    (let [d (m/midi-section {:config on-cfg :connection {:status :disconnected}
                             :midi-ui {:tab :ccmap :port-state :missing}})]
      (is (some #(some #{"c64-warning-text"} (flatten [(:style-class %)])) (:children d)))
      (is (not-any? #(= "REMAPPABLE IDS 0-51" (:text %)) (:children d)))))
  (testing "state tab is the default"
    (let [d (m/midi-section {:config on-cfg :connection {:status :disconnected}})]
      (is (some #(= "MIDI STATE" (:text %)) (:children d))))))

(deftest ui-state-helpers
  (is (true? (state/midi-ui-try-busy!)))
  (is (false? (state/midi-ui-try-busy!)))
  (state/midi-ui-assoc! :busy false)
  (is (true? (state/midi-ui-try-busy!)))
  (testing "edit! keeps text that differs from the board value"
    (state/midi-ui-assoc! :entries {0 10})
    (session/edit! 0 "11")
    (is (= {0 "11"} (get-in @state/*state [:midi-ui :edits])))
    (session/edit! 0 "10")
    (is (= {} (get-in @state/*state [:midi-ui :edits])))))
