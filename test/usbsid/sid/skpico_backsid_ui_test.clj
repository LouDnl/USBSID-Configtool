(ns usbsid.sid.skpico-backsid-ui-test
  "SIDKick-pico and BackSID events and views with a stubbed driver, and the
  SIDEmu model setting"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.config-model :as model]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.sid.backsid-plan]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.sidemu-plan :as se-plan]
   [usbsid.sid.skpico-plan :as sk-plan]
   [usbsid.state :as state]
   [usbsid.ui.sections.backsid :as s-backsid]
   [usbsid.ui.sections.sidemu :as s-sidemu]
   [usbsid.ui.sections.skpico :as s-skpico]))

(defn- no-board [& _] (throw (ex-info "device access without a stub" {})))

(use-fixtures :each
  (fn [f]
    (reset! state/*state state/initial-state)
    (with-redefs [driver/run-clone-plan!    no-board
                  driver/clone-caps         no-board
                  driver/clone-set-sidtype! no-board
                  driver/clone-sync!        no-board
                  driver/read-config!       (fn [] (future nil))]
      (f))
    (reset! state/*state state/initial-state)))

(defn- caps [chip & {:keys [types flags]}]
  {:ok true :status 0 :chip chip :sid-types (or types [:mos8580 :mos6581])
   :variants-8580 3 :variants-6581 1 :variants-fmopl 1 :persistence :explicit
   :flags (into #{:sid-ok :set-type :read-type} flags)})

(defn- setup!
  "Put a connected board with `chip` in socket one into the state."
  [chip & {:keys [dual]}]
  (swap! state/*state assoc
         :connection {:status :connected :fw-version "0.9.1" :features 0x00
                      :chipone chip :chiptwo :real}
         :config {:need-confirmation false :mirrored false
                  :socket-one {:chiptype chip :enabled true :dualsid (boolean dual)
                               :sid1 {:type :mos6581 :addr 0x00}
                               :sid2 {:type :mos6581 :addr (if dual 0x20 0xFF)}}
                  :socket-two {:chiptype :real :enabled true :dualsid false
                               :sid1 {:type :mos8580 :addr 0x40}}}
         :clone-ui {:socket-one {:chip chip :caps {1 (caps chip)}}}))

(defn- ui [& path] (get-in @state/*state (into [:clone-ui :socket-one] path)))

;;; Chip models

(defn- sk-sim
  "Return `{:io fn :chip atom :writes atom}` of a SKPico. `:stuck` ignores an
  apply, `:silent-after` is the number of sessions that answer."
  [u64? & {:keys [stuck silent-after profile]}]
  (let [version (let [text (str "SKpico0.30/" (if u64? "UDAC64" "DAC64"))
                      bs   (vec (take 32 (concat (map int text) (repeat 0))))]
                  (reduce (fn [v [i b]] (assoc v i b)) bs
                          {2 0x10, 3 0x09, 4 0x03, 5 0x0F}))
        chip    (atom {:u64 u64?
                       :version version
                       :cfg (reduce (fn [c [i v]] (assoc c i v))
                                    (vec (repeat 64 0))
                                    (merge {0 1, 1 12, 2 1, 3 14, 8 3, 9 12,
                                            10 (if u64? 14 0), 11 14, 12 5, 58 7}
                                           profile))})
        writes  (atom [])
        opened  (atom 0)
        io      (fn []
                  (let [sel (atom nil) idx (atom 0) buf (atom [])]
                    {:write-batch!
                     (fn [ws]
                       (doseq [[a v _] ws]
                         (swap! writes conj [a v])
                         (case a
                           0x1F (when (= v 0xFF) (swap! opened inc))
                           0x1E (do (reset! sel v) (reset! idx 0))
                           0x1D (cond
                                  (= v 0xFE) (when-not stuck
                                               (swap! chip assoc :cfg @buf))
                                  (and (= 0 @sel) (< v 0xFA)) (swap! buf conj v)))))
                     :read!     (fn [_ _]
                                  (cond
                                    (and silent-after (> @opened silent-after)) 0
                                    (zero? @sel) (let [v (get (:cfg @chip) @idx)]
                                                   (swap! idx inc)
                                                   v)
                                    :else (get (:version @chip) (- @sel 0xE0))))
                     :delay!    (fn [_] nil)
                     :flush!    (fn [] nil)
                     :sleep-ms! (fn [_] nil)}))]
    {:io io :chip chip :writes writes}))

(defn- bs-sim [filter-byte]
  (let [writes (atom [])
        sel    (atom nil)
        io     (fn []
                 {:write-batch! (fn [ws]
                                  (doseq [[a v _] ws]
                                    (swap! writes conj [a v])
                                    (reset! sel v)))
                  :read!        (fn [_ _] ({3 filter-byte 0x40 1 0x41 4 0x42 7 0x45 2} @sel))
                  :flush!       (fn [] nil)
                  :sleep-ms!    (fn [_] nil)})]
    {:io io :writes writes}))

(defn- runner
  "Return `[run calls]`, `run` standing for `driver/run-clone-plan!`."
  [{:keys [io]}]
  (let [calls (atom [])]
    [(fn [chip socket sid plan & _]
       (swap! calls conj [chip socket sid])
       (future (bus/run-plan! (io) plan {:base 0})))
     calls]))

(defn- event! [section type & {:as more}]
  (let [r (events/handle (merge {:event/type type :section section :socket :socket-one} more))]
    (if (future? r) @r r)))

(defn- stage! [section item value]
  (event! section :clone-settings-stage :sid 1 :item item :fx/event value))

(defn- nodes [d] (filter map? (tree-seq coll? seq d)))
(defn- button [d text] (first (filter #(= text (:text %)) (nodes d))))
(defn- texts [d] (keep :text (nodes d)))
(defn- controls [d] (set (keep (comp :item :on-value-changed) (nodes d))))
(defn- offered [d] (set (mapcat :items (nodes d))))

(defn- view [section-view]
  (section-view {:chip-key (:chip (ui)) :socket-key :socket-one :entry (ui)
                 :config (:config @state/*state)}))

;;; SKPico

(deftest skpico-regular-read-apply-verify
  (setup! :skpico)
  (let [sim (sk-sim false)
        [run calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)
      (is (= "SKPico read." (ui :msg)))
      (is (false? (ui :u64fw)))
      (stage! :skpico :sid2-volume 7.2)
      (stage! :skpico :fm-volume 3)
      (stage! :skpico :sid2-mode "6581 pseudo stereo")
      (is (= {1 {:sid2-volume 7}} (ui :staged)))
      (reset! calls [])
      (reset! (:writes sim) [])
      (event! :skpico :clone-settings-apply))
    (testing "fresh read, write, verify read"
      (is (= (repeat 3 [:skpico 1 1]) @calls)))
    (is (= 7 (get-in @(:chip sim) [:cfg 11])))
    (is (= 0 (get-in @(:chip sim) [:cfg 10])))
    (is (not-any? #{[0x1D 0xFB] [0x1D 0xFF] [0x1F 0xFB]} @(:writes sim)))
    (is (= "Profile applied and verified." (ui :msg)))
    (is (= 7 (ui :values :raw 1 :cfg 11)))
    (is (empty? (ui :staged)))
    (is (false? (ui :busy)))))

(deftest skpico-u64-pseudo-stereo-write-warns
  (setup! :skpico :dual true)
  (let [sim (sk-sim true)
        [run] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)
      (is (true? (ui :u64fw)))
      (is (some #{sk-plan/sid2-none-text} (texts (view s-skpico/settings-view))))
      (stage! :skpico :sid2-mode "8580 pseudo stereo")
      (stage! :skpico :fm-volume 5)
      (let [shown (texts (view s-skpico/settings-view))]
        (is (some #{sk-plan/pseudo-stereo-text} shown))
        (is (some #{sk-plan/profile-type-text} shown)))
      (event! :skpico :clone-settings-apply))
    (is (= [5 14 5] (mapv #(get-in @(:chip sim) [:cfg %]) [8 10 11])))
    (is (= (str "Profile applied and verified.\n" sk-plan/profile-type-text
                "\n" sk-plan/pseudo-stereo-text)
           (ui :msg)))))

(deftest skpico-defaults
  (doseq [[u64? changed restored kept]
          [[false {1 3, 3 9, 9 0, 11 2, 12 9, 58 1, 61 1} {1 12, 3 14, 9 12, 11 14, 12 5, 58 7, 61 0}
            {0 1, 8 3, 10 1, 57 2, 59 1, 60 9}]
           [true {10 2, 11 3} {10 14, 11 14} {8 5, 60 9}]]]
    (testing (if u64? "Ultimate64 firmware" "regular firmware")
      (setup! :skpico)
      (let [sim (sk-sim u64? :profile (merge changed kept))
            [run] (runner sim)
            before (:cfg @(:chip sim))]
        (with-redefs [driver/run-clone-plan! run]
          (is (true? (:disable (button (view s-skpico/settings-view) "DEFAULTS"))))
          (event! :skpico :clone-settings-read)
          (is (false? (:disable (button (view s-skpico/settings-view) "DEFAULTS"))))
          (event! :skpico :clone-settings-defaults)
          (is (= before (:cfg @(:chip sim))))
          (is (= (count restored) (count (ui :staged 1))))
          (event! :skpico :clone-settings-apply)
          (is (= "Profile applied and verified." (first (string/split-lines (ui :msg)))))
          (is (every? (fn [[i v]] (= v (get-in @(:chip sim) [:cfg i]))) (merge restored kept)))
          (event! :skpico :clone-settings-defaults)
          (is (= "Settings are at their defaults." (ui :msg)))
          (is (nil? (ui :staged))))))))

(deftest skpico-mismatch-keeps-the-staged-values
  (setup! :skpico)
  (let [[run] (runner (sk-sim false :stuck true))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)
      (stage! :skpico :panning 9)
      (event! :skpico :clone-settings-apply)))
  (is (= "Profile readback differs: profile byte 12 wrote $09, read $05." (ui :msg)))
  (is (= {1 {:panning 9}} (ui :staged))))

(deftest skpico-failed-verify-read-drops-the-values
  (setup! :skpico)
  (let [[run] (runner (sk-sim false :silent-after 3))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)
      (stage! :skpico :panning 9)
      (event! :skpico :clone-settings-apply)))
  (is (re-find #"^Profile verify read failed: .*Press READ\.$" (ui :msg)))
  (is (empty? (ui :values :raw)))
  (is (= {1 {:panning 9}} (ui :staged))))

(deftest skpico-line-change-writes-nothing
  (setup! :skpico)
  (let [[run] (runner (sk-sim false))
        sim   (sk-sim true)
        [run-u64 calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)
      (stage! :skpico :sid2-volume 7))
    (with-redefs [driver/run-clone-plan! run-u64]
      (event! :skpico :clone-settings-apply))
    (is (= 1 (count @calls)))
    (is (re-find #"firmware line changed" (ui :msg)))
    (is (true? (ui :u64fw)))
    (is (= 14 (get-in @(:chip sim) [:cfg 10])))))

(deftest skpico-views-follow-the-line
  (setup! :skpico)
  (let [read! (fn [u64?]
                (let [[run] (runner (sk-sim u64?))]
                  (with-redefs [driver/run-clone-plan! run]
                    (event! :skpico :clone-settings-read)))
                (view s-skpico/settings-view))
        common #{:sid1-digiboost :sid1-volume :sid2-digiboost :sid2-volume
                 :panning :balance :digidetect}]
    (let [d (read! false)]
      (is (= common (controls d)))
      (is (some #{"SKpico0.30/DAC64"} (texts d)))
      (is (not-any? #{sk-plan/sid2-none-text} (texts d))))
    (let [d (read! true)]
      (is (= (conj common :sid2-mode :fm-volume) (controls d)))
      (is (some #{"SKpico0.30/UDAC64"} (texts d)))
      (is (= ["None" "6581 pseudo stereo" "8580 pseudo stereo"
              "8580 DigiBoost pseudo stereo"]
             (:items (first (filter #(= :sid2-mode (:item (:on-value-changed %)))
                                    (nodes d))))))
      (is (button d "APPLY LIVE")))))

(deftest skpico-u64-sid2-mode-keeps-regular-type
  (setup! :skpico)
  (let [[run] (runner (sk-sim true :profile {8 2}))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)))
  (let [d     (view s-skpico/settings-view)
        combo (first (filter #(= :sid2-mode (:item (:on-value-changed %))) (nodes d)))]
    (is (= ["8580 DigiBoost" "None" "6581 pseudo stereo" "8580 pseudo stereo"
            "8580 DigiBoost pseudo stereo"]
           (:items combo)))
    (is (= "8580 DigiBoost" (:value combo)))))

(deftest skpico-out-of-range-value-gets-no-slider
  (setup! :skpico)
  (let [[run] (runner (sk-sim false :profile {12 40}))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :skpico :clone-settings-read)))
  (let [d (view s-skpico/settings-view)]
    (is (not (contains? (controls d) :panning)))
    (is (some #{"40"} (texts d)))))

;;; FMOpl on Ultimate64 firmware

(defn- fm-setup! [& {:keys [flags u64fw]}]
  (setup! :skpico)
  (state/clone-ui-update!
   (fn [m]
     (-> m
         (assoc-in [:socket-one :caps 1]
                   (caps :skpico :types [:mos8580 :mos6581 :fmopl] :flags flags))
         (assoc-in [:socket-one :u64fw] u64fw)
         (assoc-in [:socket-one :type-staged 1] {:type :fmopl :variant 0})))))

(defn- fm-run!
  "Open a section and press APPLY on the type row. Return `{:offered set
  :sent ids}`."
  []
  (let [sent (atom [])
        d    (s-skpico/skpico-section
              (select-keys @state/*state [:config :connection :clone-ui]))]
    (with-redefs [driver/clone-set-sidtype! (fn [_ _ id _]
                                              (swap! sent conj id)
                                              (future {:ok true :status 0 :type id}))]
      (event! :skpico :clone-set-type :sid 1))
    {:offered (offered d) :sent @sent}))

(deftest fmopl-is-not-offered-on-u64
  (let [fm    (get model/sid-type-by-key :fmopl)
        label (:label fm)]
    (testing "regular firmware offers and requests it"
      (fm-setup!)
      (let [r (fm-run!)]
        (is (contains? (:offered r) label))
        (is (= [(:id fm)] (:sent r)))))
    (doseq [[why args] [["capability flag" [:flags [:skpico-u64]]]
                        ["settings read" [:u64fw true]]]]
      (testing why
        (apply fm-setup! args)
        (let [r (fm-run!)]
          (is (not (contains? (:offered r) label)))
          (is (not-any? #{(:id fm)} (:sent r))))
        (events/handle {:event/type :clone-stage-type :section :skpico
                        :socket :socket-one :sid 1 :fx/event label})
        (is (not= :fmopl (ui :type-staged 1 :type)))))))

(deftest type-request-keeps-the-line
  (setup! :skpico)
  (state/clone-ui-assoc! :socket-one :u64fw true :values {:raw {1 {}}}
                         :staged {1 {:panning 1}}
                         :type-staged {1 {:type :mos8580 :variant 0}})
  (with-redefs [driver/clone-set-sidtype! (fn [& _] (future {:ok true :status 0 :type 2}))]
    (event! :skpico :clone-set-type :sid 1))
  (is (nil? (ui :values)))
  (is (nil? (ui :staged)))
  (is (true? (ui :u64fw))))

;;; BackSID

(deftest backsid-reads-and-never-applies
  (setup! :backsid)
  (let [sim (bs-sim 1)
        [run calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :backsid :clone-settings-read)
      (is (= "BackSID read." (ui :msg)))
      (reset! calls [])
      (stage! :backsid :filter "8580")
      (is (nil? (event! :backsid :clone-settings-apply))))
    (is (empty? @calls))
    (is (nil? (ui :staged)))
    (is (every? #(= 0x1B (first %)) @(:writes sim))))
  (let [d (view s-backsid/settings-view)]
    (is (every? (set (texts d)) ["Mixed" "1.4.7" "$02"]))
    (is (empty? (controls d)))
    (is (nil? (button d "APPLY LIVE")))
    (is (button d "READ"))))

(deftest backsid-unstable-read
  (setup! :backsid)
  (let [[run] (runner (bs-sim 9))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :backsid :clone-settings-read)))
  (is (nil? (ui :values)))
  (is (= "SID 1 read failed: unstable read of the filter type" (ui :msg))))

;;; SIDEmu model

(deftest sidemu-settings-cannot-set-the-model
  (setup! :sidemu)
  (state/clone-ui-assoc! :socket-one
                         :values {:raw {1 {0 0x8C 1 0 2 0 3 0 4 0 5 0 6 0 7 0 8 9}}})
  (is (not (contains? (controls (view s-sidemu/settings-view)) :model)))
  (stage! :sidemu :model "Custom 2")
  (is (nil? (ui :staged)))
  (state/clone-ui-assoc! :socket-one :staged {1 {:model 6}})
  (is (nil? (event! :sidemu :clone-settings-apply)))
  (is (= "No changes." (ui :msg)))
  (is (re-find #"read only" (:error (se-plan/try-write-plan {0 0x8C} {:model 6})))))
