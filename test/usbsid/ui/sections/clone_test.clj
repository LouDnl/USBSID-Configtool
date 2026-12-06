;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; clone_test.clj (Configtool)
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

(ns usbsid.ui.sections.clone-test
  "Clone chip section shell: pure helpers and the section description"
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [usbsid.ui.sections.clone :as c]
   [usbsid.ui.sections.tesid :as s-tesid]))

(defn- caps
  [& {:as over}]
  (merge {:ok true :status 0 :chip :armsid :chip-type 3
          :sid-types [:mos8580 :mos6581] :variants-8580 1 :variants-6581 1
          :variants-fmopl 1
          :persistence :volatile :flags #{:sid-ok :set-type :read-type}}
         over))

(def conn {:status :connected :fw-version "0.9.1" :features 0x00
           :chipone :armsid :chiptwo :real})

(def cfg {:need-confirmation false :mirrored false
          :socket-one {:chiptype :armsid :enabled true :dualsid false
                       :sid1 {:type :mos6581}}
          :socket-two {:chiptype :real :enabled true :dualsid false
                       :sid1 {:type :mos8580}}})

(defn- gate [& {:as over}]
  (c/gate-view (merge {:connection conn :config cfg :chip-key :armsid
                       :socket-key :socket-one :caps (caps)}
                      over)))

(defn- nodes [d] (filter map? (tree-seq coll? seq d)))
(defn- buttons [d] (filter #(= :button (:fx/type %)) (nodes d)))

;;; Type options

(deftest caps-to-type-options
  (testing "every mask combination gives only the allowed types in SIDType order"
    (doseq [types (for [a [false true] b [false true] f [false true]]
                    (vec (concat (when a [:mos8580]) (when b [:mos6581]) (when f [:fmopl]))))]
      (is (= types (mapv :key (c/caps->type-options (caps :sid-types types)))))))
  (is (= [{:key :mos8580 :label "MOS8580"} {:key :mos6581 :label "MOS6581"}]
         (c/caps->type-options (caps))))
  (testing "refused or missing caps give no options"
    (is (= [] (c/caps->type-options nil)))
    (is (= [] (c/caps->type-options (caps :ok false :status 7))))))

(deftest persistence-classes
  (let [t (map c/persistence-text [:volatile :auto :explicit :other])]
    (is (= 4 (count (distinct t))))
    (is (re-find #"reverts" (c/persistence-text :volatile)))
    (is (re-find #"flash" (c/persistence-text :explicit)))
    (is (re-find #"itself" (c/persistence-text :auto)))))

(deftest persistence-combos-in-caps
  (doseq [p [:volatile :auto :explicit]
          mask [[:mos8580] [:mos6581] [:mos8580 :mos6581 :fmopl]]]
    (let [cp (caps :persistence p :sid-types mask)]
      (is (= mask (mapv :key (c/caps->type-options cp))))
      (is (string? (c/persistence-text (:persistence cp)))))))

;;; Variant options

(deftest variant-options-from-masks
  (is (= [0] (mapv :key (c/variant-options :armsid :mos8580 (caps)))))
  (is (= [0 1] (mapv :key (c/variant-options :armsid :mos6581 (caps :variants-6581 3)))))
  (testing "labels follow the chip"
    (is (= ["Chip default" "8580 DigiBoost"]
           (mapv :label (c/variant-options :skpico :mos8580 (caps :variants-8580 3)))))
    (is (= ["Chip default" "R5" "Custom 1" "Custom 2" "Custom 3"]
           (mapv :label (c/variant-options :sidemu :mos8580 (caps :variants-8580 0xE3)))))
    (is (= ["R2" "R3" "R4" "R4AR"]
           (mapv :label (c/variant-options :sidemu :mos6581 (caps :variants-6581 0x1E))))))
  (testing "FMOpl offers the default, an empty mask and refused caps offer nothing"
    (is (= [0] (mapv :key (c/variant-options :skpico :fmopl (caps)))))
    (is (= [] (c/variant-options :armsid :mos8580 (caps :variants-8580 0))))
    (is (= [] (c/variant-options :armsid :mos8580 nil)))))

(deftest staged-normalizing
  (is (= {:type :mos6581 :variant 0}
         (c/normalize-staged :armsid (caps) nil :mos6581)))
  (is (= {:type :mos8580 :variant 0}
         (c/normalize-staged :armsid (caps) {:type :mos8580 :variant 5} :mos6581)))
  (testing "a type the caps do not allow falls back to the current type, then the first"
    (is (= {:type :mos6581 :variant 0}
           (c/normalize-staged :armsid (caps) {:type :fmopl} :mos6581)))
    (is (= {:type :mos8580 :variant 0}
           (c/normalize-staged :armsid (caps) nil :unknown))))
  (is (nil? (c/normalize-staged :armsid (caps :sid-types []) nil :mos6581)))
  (is (nil? (c/normalize-staged :armsid nil nil :mos6581))))

(deftest label-lookup
  (let [o (c/caps->type-options (caps))]
    (is (= :mos6581 (c/label->key o "MOS6581")))
    (is (nil? (c/label->key o "nope")))))

(deftest fmopl-variants-from-the-mask
  (let [labels (fn [m] (mapv :label (c/variant-options :skpico :fmopl
                                                       (caps :variants-fmopl m))))]
    (is (= ["Chip default"] (labels 1)))
    (is (= ["Chip default" "Variant 1"] (labels 3)))
    (is (= [] (labels 0))))
  (let [skpico (caps :chip :skpico :sid-types [:mos6581 :fmopl])]
    (is (= {:type :fmopl :variant 0}
           (c/normalize-staged :skpico skpico {:type :fmopl} :mos6581)))
    (is (= {:type :fmopl :variant nil}
           (c/normalize-staged :skpico (assoc skpico :variants-fmopl 0)
                               {:type :fmopl} :mos6581)))))

(deftest u64-fmopl-notice
  (let [texts (fn [flags]
                (->> (c/clone-section
                      {:chip-key   :skpico
                       :connection (assoc conn :chipone :skpico)
                       :config     (assoc-in cfg [:socket-one :chiptype] :skpico)
                       :clone-ui   {:socket-one {:chip :skpico
                                                 :caps {1 (caps :chip :skpico
                                                                :flags flags)}}}})
                     (tree-seq coll? seq)
                     (filter map?)
                     (keep :text)
                     set))]
    (is (contains? (texts #{:sid-ok :set-type :skpico-u64}) c/u64-fmopl-text))
    (is (not (contains? (texts #{:sid-ok :set-type}) c/u64-fmopl-text)))))

;;; Gate

(deftest gate-by-chip-key
  (doseq [[chip reason] [[:real :real] [:unknown :unknown] [:redipsid :redipsid]
                         [nil :no-chip]]]
    (let [g (gate :chip-key chip)]
      (is (false? (:ok g)) (str chip))
      (is (= reason (:reason g)) (str chip))
      (is (seq (:text g)))))
  (is (:ok (gate)))
  (is (= :ok (:reason (gate)))))

(deftest gate-other-refusals
  (is (= :disconnected (:reason (gate :connection (assoc conn :status :disconnected)))))
  (testing "firmware without clone commands"
    (is (= :no-clone-fw (:reason (gate :connection (assoc conn :fw-version "0.9.0")))))
    (is (= :no-clone-fw (:reason (gate :connection (dissoc conn :fw-version))))))
  (testing "the features byte does not gate"
    (is (:ok (gate :connection (dissoc conn :features)))))
  (testing "the socket holds another chip"
    (is (= :no-chip-here (:reason (gate :socket-key :socket-two))))
    (is (= :no-chip-here (:reason (gate :socket-key nil)))))
  (testing "board gate reasons"
    (is (= :need-confirmation (:reason (gate :config (assoc cfg :need-confirmation true)))))
    (is (= :socket-disabled (:reason (gate :config (assoc-in cfg [:socket-one :enabled] false))))))
  (testing "CLONE_CAPS of another chip refuses, an unread or refused answer does not"
    (is (= :chip-mismatch (:reason (gate :caps (caps :chip :skpico)))))
    (is (:ok (gate :caps nil)))
    (is (:ok (gate :caps (caps :ok false :status 7 :chip nil))))))

(deftest gate-arm2sid-without-config-endpoint
  (let [text "ARM2SID socket 2 has no config endpoint: example"
        g    (gate :cs2-text text)]
    (testing "the refusal text closes the gate and replaces the generic text"
      (is (false? (:ok g)))
      (is (= :arm2sid-cs2 (:reason g)))
      (is (= text (:text g))))
    (testing "no text or an empty one leaves the gate open"
      (is (:ok (gate :cs2-text nil)))
      (is (:ok (gate :cs2-text ""))))
    (testing "an earlier reason wins"
      (is (= :disconnected (:reason (gate :cs2-text text
                                          :connection (assoc conn :status :disconnected))))))))

;;; Buttons

(deftest buttons-enabled
  (let [g (gate) ctx {:gate g :busy? false :caps (caps) :staged {:type :mos8580 :variant 0}
                      :chip :armsid}]
    (is (every? #(c/button-enabled? % ctx) [:refresh :sync :apply]))
    (testing "busy disables everything"
      (is (not-any? #(c/button-enabled? % (assoc ctx :busy? true)) [:refresh :sync :apply])))
    (testing "a closed gate disables everything"
      (is (not-any? #(c/button-enabled? % (assoc ctx :gate (gate :chip-key :real)))
                    [:refresh :sync :apply])))
    (testing "apply needs caps, the set-type flag, and a staged type and variant the caps allow"
      (is (not (c/button-enabled? :apply (assoc ctx :caps nil))))
      (is (not (c/button-enabled? :apply (assoc ctx :caps (caps :flags #{:sid-ok})))))
      (is (not (c/button-enabled? :apply (assoc ctx :caps (caps :flags #{:set-type})))))
      (is (not (c/button-enabled? :apply (assoc ctx :staged {:type :fmopl :variant 0}))))
      (is (not (c/button-enabled? :apply (assoc ctx :staged {:type :mos8580 :variant 3}))))
      (is (not (c/button-enabled? :apply (assoc ctx :staged nil)))))
    (is (false? (c/button-enabled? :unknown ctx)))))

;;; Result texts

(deftest sync-result-lines
  (let [t (c/sync-results-text {:statuses [0 0xFF 3 0xFF]})
        lines (string/split-lines t)]
    (is (= 4 (count lines)))
    (is (= "Socket 1 SID 1: Applied and verified" (first lines)))
    (is (= "Socket 1 SID 2: Not selected" (second lines)))
    (is (re-find #"Socket 2 SID 1: The chip cannot" (nth lines 2)))
    (is (= "Socket 2 SID 2: Not selected" (last lines))))
  (is (re-find #"Sync failed: .*no clone" (c/sync-results-text nil)))
  (is (re-find #"Sync failed: Busy|Sync failed: The bus is busy"
               (c/sync-results-text {:ok false :message "The bus is busy"}))))

(deftest set-type-outcomes
  (is (= {:ok true :text "Applied and verified, live only"}
         (c/set-type-outcome {:ok true :status 0 :type 3 :message "Applied and verified"
                              :persisted false} 3)))
  (is (re-find #"stored by the chip"
               (:text (c/set-type-outcome {:ok true :type 2 :persisted true} 2))))
  (testing "an OK status with another reply type fails"
    (is (false? (:ok (c/set-type-outcome {:ok true :status 0 :type 2} 3)))))
  (is (= "The chip readback differs, the previous type is restored"
         (:text (c/set-type-outcome {:ok false :status 5 :message "The chip readback differs, the previous type is restored"} 3))))
  (is (re-find #"no clone chip commands" (:text (c/set-type-outcome nil 3)))))

(deftest sync-helpers
  (is (= 1 (c/sync-mask :socket-one)))
  (is (= 2 (c/sync-mask :socket-two)))
  (testing "confirm text per persistence class"
    (is (re-find #"wears it" (c/sync-confirm-text :skpico)))
    (is (re-find #"wears it" (c/sync-confirm-text :sidemu)))
    (doseq [k [:armsid :arm2sid :fpgasid]]
      (is (re-find #"stores nothing" (c/sync-confirm-text k))))
    (is (re-find #"never stored" (c/sync-confirm-text :armsid)))))

;;; Sockets and entries

(deftest socket-helpers
  (is (= [:socket-one] (c/sockets-with-chip conn :armsid)))
  (is (= [:socket-one :socket-two]
         (c/sockets-with-chip {:chipone :skpico :chiptwo :skpico} :skpico)))
  (is (= [] (c/sockets-with-chip conn :sidemu)))
  (let [both {:chipone :skpico :chiptwo :skpico}]
    (is (= :socket-one (c/selected-socket nil both :skpico)))
    (is (= :socket-two (c/selected-socket {:selected {:skpico :socket-two}} both :skpico)))
    (is (= :socket-one (c/selected-socket {:selected {:skpico :socket-two}} conn :armsid)))
    (is (nil? (c/selected-socket nil conn :sidemu))))
  (is (= [1] (c/sids-of-socket cfg :socket-one)))
  (is (= [1 2] (c/sids-of-socket (assoc-in cfg [:socket-one :dualsid] true) :socket-one)))
  (testing "an entry built for another chip is dropped"
    (is (= {:chip :armsid} (c/live-entry {:socket-one {:chip :armsid}} :socket-one :armsid)))
    (is (= {} (c/live-entry {:socket-one {}} :socket-one :armsid)))
    (is (nil? (c/live-entry {:socket-one {:chip :skpico}} :socket-one :armsid)))
    (is (nil? (c/live-entry nil :socket-one :armsid)))))

;;; Section description

(def ui {:socket-one {:chip :armsid :caps {1 (caps :persistence :explicit)} :msg "Capabilities read."}})

(defn- section [& {:as over}]
  (c/clone-section (merge {:chip-key :armsid :config cfg :connection conn
                           :clone-ui ui :hover-popup nil}
                          over)))

(deftest section-shows-safety-text-always
  (doseq [d [(section) (section :connection (assoc conn :status :disconnected))
             (section :chip-key :real)]]
    (is (some #(= c/safety-text (:text %)) (nodes d)))))

(deftest section-gate-notice-has-no-buttons
  (doseq [d [(section :connection (assoc conn :status :disconnected))
             (section :connection (assoc conn :fw-version "0.9.0"))
             (section :chip-key :real :connection (assoc conn :chipone :real))
             (section :clone-ui {:socket-one {:chip :armsid :caps {1 (caps :chip :skpico)}}})]]
    (is (empty? (buttons d)))
    (is (some #(= :label (:fx/type %)) (nodes d)))
    (is (not-any? #(= :combo-box (:fx/type %)) (nodes d)))))

(deftest section-arm2sid-without-config-endpoint
  (let [text "ARM2SID socket 2 has no config endpoint: example"
        d    (section :clone-ui {:socket-one {:chip :armsid :caps {1 (caps)} :cs2-text text}})]
    (testing "the refusal text shows and no button does"
      (is (some #(= text (:text %)) (nodes d)))
      (is (empty? (buttons d))))
    (testing "the socket selector stays to leave the socket"
      (is (some #(= :combo-box (:fx/type %)) (nodes d))))))

(deftest section-open-gate
  (let [d (section)
        texts (set (keep :text (buttons d)))]
    (is (= :v-box (:fx/type d)))
    (is (contains? texts "APPLY"))
    (is (contains? texts "SYNC CHIPS TO BOARD"))
    (is (every? #(false? (:disable %)) (buttons d)))
    (is (some #(= "ARMSID CLONE CHIP" (:text %)) (nodes d)))
    (is (some #(= c/sync-text (:text %)) (nodes d)))
    (is (some #(= (c/persistence-text :explicit) (:text %)) (nodes d))))
  (testing "busy disables every button and shows the bar"
    (let [d (section :clone-ui (assoc-in ui [:socket-two :busy] true))]
      (is (every? #(true? (:disable %)) (buttons d)))
      (is (some #(= :progress-bar (:fx/type %)) (nodes d)))))
  (testing "unread caps leave APPLY disabled, SYNC enabled"
    (let [d (section :clone-ui {})
          b (into {} (map (juxt :text :disable)) (buttons d))]
      (is (true? (get b "APPLY")))
      (is (false? (get b "SYNC CHIPS TO BOARD")))))
  (testing "a refused SID shows its status text"
    (let [d (section :clone-ui {:socket-one {:chip :armsid
                                            :caps {1 {:ok false :status 7}}}})]
      (is (some #(re-find #"retry later" (str (:text %))) (nodes d)))))
  (testing "dual socket shows a row per SID"
    (let [d (section :config (assoc-in cfg [:socket-one :dualsid] true))]
      (is (= 2 (count (filter #(= "APPLY" (:text %)) (buttons d))))))))

(deftest section-settings-slot
  (testing "default: no slot content"
    (is (not-any? #(= "SLOT" (:text %)) (nodes (section)))))
  (testing "the slot fn gets the context and its node is shown when the gate is open"
    (let [seen (atom nil)
          d (section :settings-view (fn [ctx] (reset! seen ctx) {:fx/type :label :text "SLOT"}))]
      (is (some #(= "SLOT" (:text %)) (nodes d)))
      (is (= :armsid (:chip-key @seen)))
      (is (= :socket-one (:socket-key @seen)))
      (is (true? (get-in @seen [:gate :ok])))))
  (testing "a closed gate does not call the slot"
    (let [called (atom false)]
      (section :chip-key :real :settings-view (fn [_] (reset! called true) nil))
      (is (false? @called)))))

(deftest socket-combo-events
  (let [d (section :connection (assoc conn :chiptwo :armsid)
                   :config (assoc-in cfg [:socket-two :chiptype] :armsid))
        combo (first (filter #(and (= :combo-box (:fx/type %))
                                   (= ["One" "Two"] (:items %)))
                             (nodes d)))]
    (is (some? combo))
    (is (= {:event/type :clone-select-socket :section :armsid}
           (:on-value-changed combo)))
    (is (false? (:disable combo)))))

;;; Chips without readback

(def tesid-cfg (assoc cfg :socket-two {:chiptype :tesid :enabled true :dualsid false
                                       :sid1 {:type :mos8580}}))
(def tesid-conn (assoc conn :chiptwo :tesid))
(def tesid-caps (caps :chip :tesid :chip-type 10 :flags #{:sid-ok :set-type}))

(deftest gate-type-only-chip
  (let [g (gate :chip-key :tesid :socket-key :socket-two :config tesid-cfg
                :connection tesid-conn :caps tesid-caps)]
    (is (:ok g)))
  (is (= :no-chip-here (:reason (gate :chip-key :tesid :connection tesid-conn)))))

(deftest section-without-readback
  (let [d (section :chip-key :tesid :config tesid-cfg :connection tesid-conn
                   :clone-ui {:socket-two {:chip :tesid :caps {1 tesid-caps}}})
        texts (set (keep :text (nodes d)))]
    (is (some #(= "TESID CLONE CHIP" %) texts))
    (is (some #(and (string? %) (string/includes? % c/no-readback-text)) texts))
    (is (contains? (set (keep :text (buttons d))) "APPLY")))
  (testing "a chip with readback gets no such line"
    (is (not-any? #(and (string? (:text %)) (string/includes? (:text %) c/no-readback-text))
                  (nodes (section))))))

(deftest sync-confirm-tesid
  (is (string/includes? (c/sync-confirm-text :tesid) "TESID stores nothing")))

(deftest tesid-section-shows-the-intro
  (let [d (s-tesid/tesid-section {:config tesid-cfg :connection tesid-conn :hover-popup nil
                                  :clone-ui {:socket-two {:chip :tesid :caps {1 tesid-caps}}}})]
    (is (some #(= s-tesid/intro-text (:text %)) (nodes d)))
    (is (contains? (set (keep :text (buttons d))) "APPLY LIVE"))
    (is (= 5 (count (filter #(= :tesid-stage (get-in % [:on-value-changed :event/type])) (nodes d)))))))

(deftest tesid-rows-show-staged-over-sent
  (is (= {:filter 1 :alt-triangle 1 :alt-saw 0 :alt-pulse 0 :alt-noise 0}
         (s-tesid/shown-values {:tesid-sent {:filter 1 :alt-triangle 0}
                                :tesid-staged {:alt-triangle 1}}))))
