(ns usbsid.sid.settings-ui-test
  "PDsid, ARMSID, ARM2SID and SIDEmu events and views with a stubbed driver,
  read on section open and the main view routing"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [usbsid.driver :as driver]
   [usbsid.events :as events]
   [usbsid.sid.armsid-plan :as arm-plan]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.pdsid-plan]
   [usbsid.sid.sidemu-plan]
   [usbsid.state :as state]
   [usbsid.ui.dialogs :as dialogs]
   [usbsid.ui.main :as main]
   [usbsid.ui.sections.armsid :as s-armsid]
   [usbsid.ui.sections.clone-settings]
   [usbsid.ui.sections.pdsid :as s-pdsid]
   [usbsid.ui.sections.sidemu :as s-sidemu]))

(use-fixtures :each
  (fn [f]
    (reset! state/*state state/initial-state)
    (f)
    (reset! state/*state state/initial-state)))

(defn- caps [chip]
  {:ok true :status 0 :chip chip :sid-types [:mos8580 :mos6581]
   :variants-8580 1 :variants-6581 1 :persistence :volatile
   :flags #{:sid-ok :set-type :read-type}})

(defn- setup!
  "Put a connected board with `chip` in socket one into the state."
  [chip & {:keys [dual]}]
  (swap! state/*state assoc
         :connection {:status :connected :fw-version "0.9.1" :features 0x02
                      :chipone chip :chiptwo :real}
         :config {:need-confirmation false :mirrored false
                  :socket-one {:chiptype chip :enabled true :dualsid (boolean dual)
                               :sid1 {:type :mos6581 :addr 0x00}
                               :sid2 {:type :mos6581 :addr (if dual 0x20 0xFF)}}
                  :socket-two {:chiptype :real :enabled true :dualsid false
                               :sid1 {:type :mos8580 :addr 0x40}}}
         :clone-ui {:socket-one {:chip chip :caps {1 (caps chip)}}}))

(defn- ui [& path] (get-in @state/*state (into [:clone-ui :socket-one] path)))

(defn- wait-idle []
  (loop [i 0] (when (and (< i 300) (ui :busy)) (Thread/sleep 10) (recur (inc i)))))

;;; Chip models

(defn- arm-sim
  "Return `{:io fn :chip atom :writes atom}` of an ARM chip per channel base.
  `:stuck` ignores filter commands, `:silent` is a base that fails the
  identity check, `:mem` maps a memory query argument to its reply bytes."
  [& {:keys [stuck silent mem]}]
  (let [chip   (atom {0x00 {:p 0x00 :q 0x00} 0x20 {:p 0x00 :q 0x00}})
        writes (atom [])
        io     (fn [base]
                 (let [arg (atom 0) query (atom nil)]
                   {:write-batch!
                    (fn [ws]
                      (doseq [[a v _] ws
                              :let [off (- a base)]]
                        (swap! writes conj [base off v])
                        (case off
                          0x1F (do (reset! arg v)
                                   ;; the identity letters end with `D`
                                   (when (= v 0x44) (reset! query v)))
                          0x1E (cond
                                 (= v 0x49) (reset! query @arg)
                                 (= v 0x4D) (reset! query [:mem @arg])
                                 (and (= v 0x45) (not stuck))
                                 (let [a @arg
                                       n (- (bit-shift-right a 4) 8)
                                       k (if (< n 2) :p :q)
                                       s (if (even? n) 4 0)]
                                   (when (<= 0 n 3)
                                     (swap! chip update-in [base k]
                                            #(bit-or (bit-and % (if (= s 4) 0x0F 0xF0))
                                                     (bit-shift-left (bit-and a 15) s))))))
                          nil)))
                    :read!
                    (fn [a _]
                      (let [low (= 0x1B (- a base))]
                        (case @query
                          0x44 (if (= silent base) 0 (if low 0x4E 0x4F))
                          0x46 0x36
                          0x48 (get-in @chip [base (if low :p :q)])
                          0x56 (if low 3 12)
                          (get-in mem [(second @query) (if low 0 1)] 0))))
                    :flush!    (fn [] nil)
                    :sleep-ms! (fn [_] nil)}))]
    {:io io :chip chip :writes writes}))

(defn- sidemu-sim
  [& {:keys [stuck]}]
  (let [regs   (atom {0 0x8C 1 0x00 2 0 3 0 4 0 5 0 6 0 7 0 8 0x09 0xFE 0x53})
        writes (atom [])
        sel    (atom nil)
        io     (fn [_]
                 {:write-batch!
                  (fn [ws]
                    (doseq [[a v _] ws]
                      (swap! writes conj [a v])
                      (case a
                        0x1E (reset! sel v)
                        0x1F (when-not (or stuck (= 0xFE @sel))
                               (swap! regs assoc @sel v)))))
                  :read!     (fn [_ _] (get @regs @sel))
                  :delay!    (fn [_] nil)
                  :flush!    (fn [] nil)
                  :sleep-ms! (fn [_] nil)})]
    {:io io :chip regs :writes writes}))

(defn- pd-sim []
  (let [writes (atom [])
        io     (fn [_]
                 {:write-batch! (fn [ws] (swap! writes into (map (comp vec butlast) ws)))
                  :read!        (fn [a _] (case a 0x1E 0x53, 0x1F 0x01, 0x1D 0x91))
                  :delay!       (fn [_] nil)
                  :flush!       (fn [] nil)
                  :sleep-ms!    (fn [_] nil)})]
    {:io io :writes writes}))

(defn- runner
  "Return `[run calls]`, `run` standing for `driver/run-clone-plan!`."
  [{:keys [io]}]
  (let [calls (atom [])]
    [(fn [chip socket sid plan & _]
       (swap! calls conj [chip socket sid])
       (let [base (if (= 2 sid) 0x20 0x00)]
         (future (bus/run-plan! (io base) plan {:base base}))))
     calls]))

(defn- event! [section type & {:as more}]
  (let [r (events/handle (merge {:event/type type :section section :socket :socket-one} more))]
    (if (future? r) @r r)))

(defn- stage! [section sid item value]
  (event! section :clone-settings-stage :sid sid :item item :fx/event value))

(defn- nodes [d] (filter map? (tree-seq coll? seq d)))
(defn- button [d text] (first (filter #(= text (:text %)) (nodes d))))
(defn- texts [d] (keep :text (nodes d)))

;;; ARMSID

(deftest armsid-read-apply-verify
  (setup! :armsid)
  (let [sim (arm-sim)
        [run calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :armsid :clone-settings-read)
      (is (= {1 {:type 0x36 :p 0 :q 0 :major 3 :minor 12}} (ui :values :raw)))
      (is (= "ARMSID read." (ui :msg)))
      (stage! :armsid 1 :strength-6581 "Galway-")
      (stage! :armsid 1 :lowest-8580 "30 Hz")
      (reset! calls [])
      (reset! (:writes sim) [])
      (event! :armsid :clone-settings-apply))
    (testing "fresh read, then the write session"
      (is (= (repeat 2 [:armsid 1 1]) @calls)))
    (is (= {:p 0xC0 :q 0x0D} (get @(:chip sim) 0x00)))
    (testing "RAM save sent, flash save never"
      (is (some #{[0 0x1F 0xC0]} @(:writes sim)))
      (is (not-any? #{[0 0x1F 0xCF]} @(:writes sim))))
    (is (= 0xC0 (ui :values :raw 1 :p)))
    (is (empty? (ui :staged)))
    (is (= "SID 1 applied and verified." (ui :msg)))
    (is (false? (ui :busy)))))

(deftest armsid-mismatch-keeps-the-staged-values
  (setup! :armsid)
  (let [[run] (runner (arm-sim :stuck true))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :armsid :clone-settings-read)
      (stage! :armsid 1 :strength-6581 "Galway-")
      (event! :armsid :clone-settings-apply)))
  (is (= {1 {:strength-6581 3}} (ui :staged)))
  (is (re-find #"SID 1 readback differs: 6581 filter strength" (ui :msg))))

(deftest arm2sid-reads-and-writes-both-channels
  (setup! :arm2sid :dual true)
  (let [sim (arm-sim)
        [run calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read)
      (is (= [[:arm2sid 1 1] [:arm2sid 1 2]] @calls))
      (stage! :arm2sid 2 :central-8580 "3 kHz")
      (reset! calls [])
      (event! :arm2sid :clone-settings-apply))
    (is (= (repeat 2 [:arm2sid 1 2]) @calls))
    (is (= {:p 0 :q 0x30} (get @(:chip sim) 0x20)))
    (is (= {:p 0 :q 0} (get @(:chip sim) 0x00))))
  (let [d (s-armsid/settings-view {:chip-key :arm2sid :socket-key :socket-one
                                   :entry (ui)})]
    (is (every? (set (texts d)) ["LEFT CHANNEL (SID 1)" "RIGHT CHANNEL (SID 2)"]))))

(deftest arm2sid-keeps-the-channel-read-before-a-failure
  (setup! :arm2sid :dual true)
  (let [[run] (runner (arm-sim :silent 0x20))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read)))
  (is (= [1] (keys (ui :values :raw))))
  (is (re-find #"^SID 2 read failed: expect failed" (ui :msg))))

(defn- arm-view [chip]
  (s-armsid/settings-view {:chip-key chip :socket-key :socket-one :entry (ui)}))

(defn- memory-writes
  "Return the `[base off value]` writes of memory map commands."
  [sim]
  (filter (fn [[_ off v]] (and (= 0x1E off) (= 0x4D v))) @(:writes sim)))

(deftest arm2sid-shows-the-memory-map-read-only
  (setup! :arm2sid :dual true)
  (let [sim   (arm-sim :mem {0x4D [0x00 0] 0x58 [0 0x01] 0x4C [0x21 0] 0x48 [0 0]})
        [run] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read))
    (is (= "ARM2SID read." (ui :msg)))
    (testing "queried through SID 1 only"
      (is (= (repeat 4 [0x00 0x1E 0x4D]) (memory-writes sim))))
    (let [d (arm-view :arm2sid)]
      (is (every? (set (texts d))
                  ["EMULATION AND ADDRESS MAP" "Emulation mode" "SID" "Socket"
                   "SID/1 (map0)" "SID L" "SID/2 (map4)" "None"]))
      (is (not-any? #{"map0 $D400" "map1 $D420"} (texts d)))
      (testing "socket shows no SID on $D420, the note names the stored value"
        (is (not-any? #{"SID R"} (texts d)))
        (is (some #{(str "Note: the chip stores map1=sid-r, the values above are the "
                         "vendor configurator view of emulation mode sid on pin "
                         "connection socket; unused in emulation mode sid: ntsc-fm-ref")}
                  (texts d))))
      (testing "no control for a memory setting"
        (is (empty? (filter (set (map :id arm-plan/memory-items))
                            (keep (comp :item :on-value-changed) (nodes d))))))))
  (testing "a staged memory item is ignored"
    (stage! :arm2sid 1 :emulation "SFX")
    (is (nil? (ui :staged)))))

(deftest arm2sid-apply-keeps-the-memory-map
  (setup! :arm2sid :dual true)
  (let [sim   (arm-sim :mem {0x4D [0x01 0]})
        [run] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read)
      (stage! :arm2sid 1 :strength-6581 "Galway-")
      (event! :arm2sid :clone-settings-apply))
    (is (= "SID 1 applied and verified." (ui :msg)))
    (is (= [1 0] (ui :values :raw 1 :mem :m)))
    (is (some #(= (str "Note: the chip stores map6=none map7=none, the values above "
                       "are the vendor configurator view of emulation mode sfx on pin "
                       "connection wire; unused in emulation mode sfx: downmix map0 "
                       "map1 map2 map3 map4 map5")
                  %)
              (texts (arm-view :arm2sid))))))

(deftest arm2sid-sid-and-sfx-on-socket
  (testing "SID/1 sid-l, SID/2 sfx: SID 2 of the socket is refused before any bus access"
    (setup! :arm2sid :dual true)
    (let [mem         {0x4D [0x02 0x80] 0x58 [0 0x01] 0x4C [0x21 0x04] 0x48 [0x02 0]}
          [run calls] (runner (arm-sim :silent 0x20 :mem mem))]
      (with-redefs [driver/run-clone-plan! run]
        (event! :arm2sid :clone-settings-read))
      (is (= [[:arm2sid 1 1]] @calls))
      (is (string/includes?
           (ui :msg)
           (str "SID 2 read failed: ARM2SID socket 1 SID 2 has no config endpoint: the "
                "map read through socket 1 SID 1 (pin connection socket, emulation mode "
                "sfx+sid) places sfx (map4) on CS2")))
      (let [t (set (texts (arm-view :arm2sid)))]
        (is (every? t ["SFX+SID" "Socket" "SID L" "SFX"]))
        (is (not-any? t ["SID R" "SID M"]))
        (is (t (str "Note: the chip stores map1=sid-r map2=sid-m map4=sid-r, the values "
                    "above are the vendor configurator view of emulation mode sfx+sid on "
                    "pin connection socket")))))))

(deftest armsid-sends-no-memory-command
  (setup! :armsid)
  (let [sim   (arm-sim)
        [run] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :armsid :clone-settings-read))
    (is (empty? (memory-writes sim)))
    (is (not-any? #{"EMULATION AND ADDRESS MAP"} (texts (arm-view :armsid))))))

(deftest arm2sid-refuses-sid-2-behind-cs2
  (doseq [[mode label] [[1 "sfx"] [2 "sfx+sid"] [3 "sfx"]]]
    (setup! :arm2sid :dual true)
    (let [[run calls] (runner (arm-sim :silent 0x20 :mem {0x4D [mode 0]}))]
      (with-redefs [driver/run-clone-plan! run]
        (event! :arm2sid :clone-settings-read))
      (testing "no session runs for SID 2"
        (is (= [[:arm2sid 1 1]] @calls)))
      (is (= [1] (keys (ui :values :raw))))
      (is (re-find #"^SID 2 read failed: ARM2SID socket 1 SID 2 has no config endpoint:"
                   (ui :msg)))
      (is (string/includes? (ui :msg)
                            (str "(pin connection wire, emulation mode " label
                                 ") places sfx (map6, map7) on CS2"))
          mode))))

(deftest arm2sid-sid-2-with-a-sid-role-is-read
  (setup! :arm2sid :dual true)
  (let [mem         {0x4D [0x00 0] 0x4C [0x21 0] 0x48 [0x21 0]}
        [run calls] (runner (arm-sim :mem mem))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read))
    (is (= [[:arm2sid 1 1] [:arm2sid 1 2]] @calls))
    (is (= "ARM2SID read." (ui :msg)))))

(deftest arm2sid-names-the-mode-when-apply-finds-sid-2-silent
  (setup! :arm2sid :dual true)
  (let [[run] (runner (arm-sim))
        [gone] (runner (arm-sim :silent 0x20 :mem {0x4D [1 0]}))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :arm2sid :clone-settings-read)
      (stage! :arm2sid 2 :central-8580 "3 kHz"))
    (with-redefs [driver/run-clone-plan! gone]
      (event! :arm2sid :clone-settings-apply)))
  (is (re-find #"^SID 2 read failed" (ui :msg)))
  (is (string/includes? (ui :msg) "ARM2SID emulation mode reads sfx:"))
  (is (= {2 {:central-8580 0x6}} (ui :staged))))

(deftest read-failure-drops-the-values
  (setup! :armsid)
  (state/clone-ui-assoc! :socket-one :values {:raw {1 {}}})
  (with-redefs [driver/run-clone-plan! (fn [& _] (future {:ok false :message "The bus is busy"}))]
    (event! :armsid :clone-settings-read))
  (is (nil? (ui :values)))
  (is (= "SID 1 read failed: The bus is busy" (ui :msg))))

(deftest filter-outside-range-has-a-repair-control
  (setup! :armsid)
  (state/clone-ui-assoc! :socket-one
                         :values {:raw {1 {:type 0x36 :p 0x05 :q 0 :major 2 :minor 0}}})
  (let [d     (s-armsid/settings-view {:chip-key :armsid :socket-key :socket-one
                                       :entry (ui)})
        items (set (keep (comp :item :on-value-changed) (nodes d)))]
    (is (= #{:strength-6581 :lowest-6581 :central-8580 :lowest-8580} items))
    (is (nil? (some #(when (= :lowest-6581 (:item (:on-value-changed %)))
                       (:value %))
                    (nodes d))))
    (is (some #{(str "Note: SID 1 6581 lowest filter freq stores nibble $5 (signed +5) "
                     "outside its range -1..+1, the vendor configurator shows 215 Hz")}
              (texts d))))
  (testing "another change alone stays refused"
    (is (re-find #"not understood"
                 (:error (arm-plan/try-write-plan {:p 0x05 :q 0}
                                                  {:strength-6581 1})))))
  (testing "a value for the item itself builds a plan"
    (is (nil? (:error (arm-plan/try-write-plan {:p 0x05 :q 0}
                                               {:lowest-6581 1}))))))

;;; SIDEmu

(deftest sidemu-read-apply-verify
  (setup! :sidemu)
  (let [sim (sidemu-sim)
        [run] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :sidemu :clone-settings-read)
      (is (= "SIDEmu read." (ui :msg)))
      (stage! :sidemu 1 :osc2 "On")
      (stage! :sidemu 1 :pot-x 5.2)
      (stage! :sidemu 1 :model "R2")
      (is (= {1 {:osc2 1 :pot-x 5}} (ui :staged)))
      (reset! (:writes sim) [])
      (event! :sidemu :clone-settings-apply))
    (is (= 0x9C (get @(:chip sim) 0)))
    (is (= 0x59 (get @(:chip sim) 8)))
    (is (= "SID 1 applied and verified." (ui :msg)))
    (is (empty? (ui :staged)))))

(deftest sidemu-mismatch
  (setup! :sidemu)
  (let [[run] (runner (sidemu-sim :stuck true))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :sidemu :clone-settings-read)
      (stage! :sidemu 1 :osc2 "On")
      (event! :sidemu :clone-settings-apply)))
  (is (= "SID 1 readback differs: offset $00 wrote $9C, read $8C." (ui :msg)))
  (is (= {1 {:osc2 1}} (ui :staged))))

(deftest apply-without-changes-sends-nothing
  (setup! :sidemu)
  (let [[run calls] (runner (sidemu-sim))]
    (with-redefs [driver/run-clone-plan! run]
      (event! :sidemu :clone-settings-read)
      (stage! :sidemu 1 :filter "On")
      (reset! calls [])
      (is (nil? (event! :sidemu :clone-settings-apply))))
    (is (empty? @calls)))
  (is (= "No changes." (ui :msg)))
  (events/handle {:event/type :clone-settings-revert :socket :socket-one})
  (is (nil? (ui :staged))))

;;; PDsid

(deftest pdsid-reads-and-never-applies
  (setup! :pdsid)
  (let [sim (pd-sim)
        [run calls] (runner sim)]
    (with-redefs [driver/run-clone-plan! run]
      (event! :pdsid :clone-settings-read)
      (reset! calls [])
      (is (nil? (event! :pdsid :clone-settings-apply))))
    (is (empty? @calls))
    (is (= [[0x1D 0x50] [0x1E 0x44] [0x1D 0x00]] @(:writes sim))))
  (is (= "PDsid read." (ui :msg)))
  (let [d (s-pdsid/settings-view {:chip-key :pdsid :socket-key :socket-one :entry (ui)})]
    (is (every? (set (texts d)) ["8580" "$91 145"]))
    (is (nil? (button d "APPLY LIVE")))
    (is (button d "READ"))))

;;; Type and sync

(deftest type-request-and-sync-forget-the-settings
  (doseq [chip [:armsid :arm2sid :pdsid :sidemu :skpico :backsid]]
    (setup! chip)
    (state/clone-ui-assoc! :socket-one :values {:raw {1 {}}} :staged {1 {:osc1 1}}
                           :type-staged {1 {:type :mos8580 :variant 0}})
    (with-redefs [driver/clone-set-sidtype! (fn [& _] (future {:ok true :status 0 :type 2}))
                  driver/read-config!       (fn [] (future nil))]
      (event! chip :clone-set-type :sid 1))
    (is (nil? (ui :values)) chip)
    (is (nil? (ui :staged)) chip)
    (state/clone-ui-assoc! :socket-one :values {:raw {1 {}}})
    (let [fut (atom nil)]
      (with-redefs [dialogs/confirm!    (fn [_ _ on-ok] (reset! fut (on-ok)))
                    driver/clone-sync!  (fn [_] (future {:ok true :status 0 :statuses [0 0xFF 0xFF 0xFF]}))
                    driver/read-config! (fn [] (future nil))]
        (events/handle {:event/type :clone-sync :section chip :socket :socket-one})
        @@fut))
    (is (nil? (ui :values)) chip)))

;;; SIDEmu custom model guard

(defn- set-custom-type!
  "Request SID type `type` with variant `variant` on a SIDEmu whose custom
  model flags at offset `off` read `flags`. Return `{:sent [...] :plans [...]
  :writes [...] :regs {offset byte} :msg str}`."
  [type variant off flags & {:keys [fail]}]
  (setup! :sidemu)
  (state/clone-ui-update!
   assoc-in [:socket-one :caps 1]
   (assoc (caps :sidemu) :variants-8580 0xE3 :variants-6581 0xFF))
  (state/clone-ui-update!
   assoc-in [:socket-one :type-staged 1] {:type type :variant variant})
  (let [sim       (sidemu-sim)
        _         (swap! (:chip sim) assoc off flags)
        [run calls] (runner sim)
        sent      (atom [])]
    (with-redefs [driver/run-clone-plan! (if fail
                                           (fn [& _] (future {:ok false :message "stub"}))
                                           run)
                  driver/clone-set-sidtype! (fn [& args]
                                              (swap! sent conj (vec args))
                                              (future {:ok true :status 0
                                                       :type (nth args 2)}))
                  driver/read-config! (fn [] (future nil))]
      (event! :sidemu :clone-set-type :sid 1))
    {:sent @sent :plans @calls :writes @(:writes sim)
     :regs @(:chip sim)
     :msg  (ui :sid-msgs 1)}))

(deftest sidemu-custom-type-reads-the-flags-first
  (testing "an enabled model with the staged core is requested"
    (let [r (set-custom-type! :mos8580 6 0x20 0x03)]
      (is (= [[1 1 2 6]] (:sent r)))
      (is (= [[:sidemu 1 1]] (:plans r)))
      (is (some #{[0x1E 0x20]} (:writes r)))
      (is (= 0x03 (get-in r [:regs 0x20]))))
    (is (= [[1 1 3 6]] (:sent (set-custom-type! :mos6581 6 0x20 0x01)))))
  (testing "a disabled model is refused, nothing is requested"
    (let [r (set-custom-type! :mos6581 5 0x10 0x00)]
      (is (= [] (:sent r)))
      (is (= "Custom model 1 is disabled in the chip" (:msg r)))))
  (testing "another core is refused"
    (let [r (set-custom-type! :mos6581 7 0x30 0x03)]
      (is (= [] (:sent r)))
      (is (re-find #"8580 core" (:msg r)))))
  (testing "a failed read is refused"
    (let [r (set-custom-type! :mos8580 6 0x20 0x03 :fail true)]
      (is (= [] (:sent r)))
      (is (= "Custom model flags not read: stub" (:msg r)))))
  (testing "a built in model reads no flags"
    (let [r (set-custom-type! :mos8580 1 0x20 0x00)]
      (is (= [[1 1 2 1]] (:sent r)))
      (is (= [] (:plans r))))))

;;; Read on section open

(defn- open!
  "Navigate to `chip` with stubbed caps `answer`. Return the plan calls."
  [chip answer]
  (let [calls (atom [])]
    (with-redefs [driver/clone-caps      (fn [_ _] answer)
                  driver/run-clone-plan! (fn [c s n & _]
                                           (swap! calls conj [c s n])
                                           (future {:ok false :message "stub"}))]
      (events/handle {:event/type :navigate :section chip})
      (wait-idle))
    @calls))

(deftest open-reads-the-settings
  (doseq [chip [:fpgasid :armsid :arm2sid :pdsid :sidemu :skpico :backsid]]
    (setup! chip)
    (is (= [[chip 1 1]] (open! chip (caps chip))) chip)
    (is (false? (ui :busy)))))

(deftest open-refusals-send-no-plan
  (doseq [chip [:fpgasid :armsid :sidemu]]
    (testing "disconnected"
      (setup! chip)
      (swap! state/*state assoc-in [:connection :status] :disconnected)
      (is (= [] (open! chip (caps chip)))))
    (testing "config not acknowledged"
      (doseq [k [:need-confirmation :config-unacknowledged]]
        (setup! chip)
        (swap! state/*state assoc-in [:config k] true)
        (is (= [] (open! chip (caps chip))) k)))
    (testing "mirrored"
      (setup! chip)
      (swap! state/*state assoc-in [:config :mirrored] true)
      (is (= [] (open! chip (caps chip)))))
    (testing "capabilities missing, refused, of another chip or without SID_OK"
      (doseq [answer [nil
                      {:ok false :status 7}
                      (caps :skpico)
                      (assoc (caps chip) :flags #{})]]
        (setup! chip)
        (is (= [] (open! chip answer)) (pr-str answer))))))

(deftest refresh-reads-caps-only
  (setup! :armsid)
  (let [n (atom 0)]
    (with-redefs [driver/clone-caps      (fn [_ _] (caps :armsid))
                  driver/run-clone-plan! (fn [& _] (swap! n inc) (future {:ok true}))]
      @(events/handle {:event/type :clone-refresh :section :armsid :socket :socket-one}))
    (is (zero? @n))))

(deftest settings-refused-without-io
  (setup! :armsid)
  (let [n (atom 0)]
    (with-redefs [driver/run-clone-plan! (fn [& _] (swap! n inc) (future {:ok true}))]
      (state/clone-ui-assoc! :socket-two :busy true)
      (is (nil? (events/handle {:event/type :clone-settings-read :section :armsid
                                :socket :socket-one})))
      (state/clone-ui-assoc! :socket-two :busy false)
      (swap! state/*state assoc-in [:config :config-unacknowledged] true)
      (is (nil? (events/handle {:event/type :clone-settings-read :section :armsid
                                :socket :socket-one}))))
    (is (zero? @n))))

;;; Main view

(defn- panel [chip]
  (let [s @state/*state]
    (main/content-panel {:active-section chip :config (:config s)
                         :connection (:connection s) :clone-ui (:clone-ui s)})))

(deftest main-view-routes-the-sections-without-io
  (let [io (atom 0)
        no (fn [& _] (swap! io inc) (throw (ex-info "device access in a view" {})))]
    (with-redefs [driver/run-clone-plan! no
                  driver/clone-caps      no
                  driver/features        no]
      (doseq [chip [:fpgasid :armsid :arm2sid :pdsid :sidemu :skpico :backsid]]
        (setup! chip)
        (let [d (:content (panel chip))]
          (is (button d "READ") chip)
          (is (some #{"Press READ to load the chip settings."} (texts d)) chip))
        (state/clone-ui-assoc! :socket-one :msg "marker")
        (is (some #{"marker"} (texts (panel chip))) chip)))
    (is (zero? @io))))

(deftest views-with-values
  (setup! :sidemu)
  (state/clone-ui-assoc! :socket-one :values {:raw {1 {0 0x8C 1 0 2 0 3 0 4 0 5 0 6 0 7 0 8 9}}}
                         :staged {1 {:osc1 0}})
  (let [view (fn [busy] (s-sidemu/settings-view {:chip-key :sidemu :socket-key :socket-one
                                                 :entry (ui) :busy? busy}))
        d    (view false)]
    (is (false? (:disable (button d "APPLY LIVE"))))
    (is (some #(re-find #"^Oscillator 1 \*" %) (texts d)))
    (is (= #{:osc1 :osc2 :osc3 :extin :filter :leds :speech :pot-x :pot-y}
           (set (keep (comp :item :on-value-changed) (nodes d)))))
    (is (every? #(true? (:disable %))
                (filter #(= :button (:fx/type %)) (nodes (view true)))))))
