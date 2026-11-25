(ns usbsid.midi.patch-backend-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.midi.backend :as be]
   [usbsid.midi.patch :as pt]
   [usbsid.midi.patchio :as pio]
   [usbsid.midi.patch-test :as pd]
   [usbsid.midi.transport :as tr]))

(defn- initial-store []
  {:sid   (vec (repeat 32 (zipmap (map :key pt/sid-fields) (repeat 0))))
   :fmopl (vec (repeat 32 (zipmap (map :key pt/fmopl-fields) (repeat 0))))
   :arp   (vec (repeat 16 {:offsets (vec (repeat 16 0)) :loop-start 0 :step-count 0}))})

(def ^:private by-cmd
  (into {} (mapcat (fn [[k {:keys [load dump save]}]]
                     [[load [:load k]] [dump [:dump k]] [save [:save k]]]))
          pt/kinds))

(defn- board
  "Simulated board. LOAD stores (arp with the firmware clamp), DUMP replies,
  capture copies :live into the slot. Options :ignore-load? drops LOADs."
  [& {:keys [ignore-load?]}]
  (let [st (atom (initial-store))
        live {:sid pd/sid :fmopl pd/opl}]
    [(fn [f]
       (when-let [[op k] (by-cmd (nth f 2))]
         (case op
           :load (do (when-not ignore-load?
                       (let [{:keys [index data]} (pt/parse-patch-data k f)]
                         (swap! st assoc-in [k index]
                                (if (= :arp k) (pt/normalize-arp data) data))))
                     nil)
           :dump (let [i (nth f 3)] [(pt/patch-data-frame k i (get-in @st [k i]))])
           :save (do (swap! st assoc-in [k (nth f 4)] (live k)) nil))))
     st]))

(defn- setup [& opts]
  (let [[script st] (apply board opts)
        t (tr/fake-transport {:script script :pace-ms 0})]
    (tr/open! t nil)
    {:t t :st st :b (be/sysex-backend t {:send-timeout-ms 5})}))

(defn- frames [t] (mapv :frame (tr/sent t)))

(deftest read-one
  (let [{:keys [b t]} (setup)]
    (is (= {:index 3 :data (get-in (initial-store) [:sid 3])} (be/patch-read! b :sid 3)))
    (is (= [(pt/patch-dump-frame :sid 3)] (frames t)))
    (is (= {:error :bad-index} (be/patch-read! b :arp 16)))
    (is (= 1 (count (frames t))))))

(deftest read-all
  (let [{:keys [b t]} (setup)]
    (is (= 32 (count (:entries (be/patch-read-all! b :fmopl)))))
    (is (= 16 (count (:entries (be/patch-read-all! b :arp)))))
    (is (= 48 (count (frames t))))))

(deftest write-verifies
  (let [{:keys [b t st]} (setup)]
    (doseq [[k i d] [[:sid 5 pd/sid] [:fmopl 31 pd/opl] [:arp 15 pd/arp]]]
      (is (= {:ok true :data d} (be/patch-write! b k i d)) (name k))
      (is (= d (get-in @st [k i]))))
    (is (= [(pt/patch-load-frame :sid 5 pd/sid) (pt/patch-dump-frame :sid 5)]
           (subvec (frames t) 0 2)))))

(deftest arp-clamp-is-expected
  (let [{:keys [b st]} (setup)
        d (assoc pd/arp :step-count 4 :loop-start 3)]
    (is (= {:ok true :data d} (be/patch-write! b :arp 0 d)))
    (let [{:keys [b]} (setup)
          bad (assoc pd/arp :loop-start 6)]
      (testing "locally refused, no frame sent"
        (is (= {:error :out-of-range :field :loop-start} (be/patch-write! b :arp 0 bad)))))
    (is (= 3 (get-in @st [:arp 0 :loop-start])))))

(deftest write-local-refusal-sends-nothing
  (let [{:keys [b t]} (setup)]
    (is (= {:error :out-of-range :field :resonance}
           (be/patch-write! b :sid 0 (assoc pd/sid :resonance 99))))
    (is (= {:error :bad-index} (be/patch-write! b :sid 32 pd/sid)))
    (is (= [] (frames t)))))

(deftest write-ignored-by-board
  (let [{:keys [b]} (setup :ignore-load? true)
        r (be/patch-write! b :sid 5 pd/sid)]
    (is (= :refused-by-board (:error r)))))

(deftest write-no-reply
  (let [t (tr/fake-transport {:script (constantly nil) :pace-ms 0})
        _ (tr/open! t nil)
        b (be/sysex-backend t {:send-timeout-ms 5})]
    (with-redefs [tr/default-timeout-ms 5]
      (is (= {:error :no-reply} (be/patch-write! b :fmopl 1 pd/opl)))
      (is (= {:error :read-failed :index 0} (be/patch-read-all! b :sid))))))

(deftest capture
  (let [{:keys [b t st]} (setup)]
    (is (= {:ok true :data pd/sid} (be/patch-capture! b :sid 3 7)))
    (is (= {:ok true :data pd/opl} (be/patch-capture! b :fmopl 15 9)))
    (is (= pd/sid (get-in @st [:sid 7])))
    (is (= [(pt/patch-capture-frame :sid 3 7) (pt/patch-dump-frame :sid 7)]
           (subvec (frames t) 0 2)))
    (testing "local refusals"
      (is (= {:error :no-capture} (be/patch-capture! b :arp 0 0)))
      (is (= {:error :bad-channel} (be/patch-capture! b :sid 16 0)))
      (is (= {:error :bad-index} (be/patch-capture! b :sid 0 32)))
      (is (= 4 (count (frames t)))))))

(deftest cdc-placeholder
  (let [b (be/cdc-backend) ni {:error :not-implemented}]
    (is (= ni (be/patch-read! b :sid 0)))
    (is (= ni (be/patch-read-all! b :sid)))
    (is (= ni (be/patch-write! b :sid 0 pd/sid)))
    (is (= ni (be/patch-capture! b :sid 0 0)))))

(def ^:private dir "target/patchio-test/")

(deftest patchio-files
  (.mkdirs (java.io.File. dir))
  (let [j (str dir "lead.json") s (str dir "bank.syx")
        items [{:kind :sid :index 1 :data pd/sid} {:kind :arp :index 2 :data pd/arp}]]
    (is (= {:ok true} (pio/save-patch-json! j :sid pd/sid :name "lead")))
    (is (= {:kind :sid :data pd/sid :name "lead"} (pio/load-patch-json j)))
    (is (= {:ok true} (pio/export-syx! s items)))
    (is (= {:items items :skipped 0} (pio/import-syx s)))
    (is (= :io (:error (pio/load-patch-json (str dir "missing.json")))))
    (is (= :io (:error (pio/import-syx (str dir "missing.syx")))))
    (is (= :out-of-range (:error (pio/save-patch-json! j :sid (assoc pd/sid :resonance 99)))))))
