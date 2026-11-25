(ns usbsid.midi.patch-test
  (:require
   [clojure.data.json :as json]
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing]]
   [usbsid.midi.files :as files]
   [usbsid.midi.patch :as pt]))

(defn- hex [s] (mapv #(Integer/parseInt % 16) (string/split s #"\s+")))

(def sid
  {:tmpl-contr 0x41 :tmpl-attdec 0x29 :tmpl-susrel 0xA5 :tmpl-pwmlo 0 :tmpl-pwmhi 8
   :filter-cutoff 0x07FF :resonance 9 :filter-routing 7 :filter-mode 0x10
   :lfo-wave 2 :lfo-rate 0x30 :lfo-depth 0x40 :lfo-dest 1
   :arp-mode 5 :arp-rate 0x20 :arp-octaves 2 :bend-range 2
   :lfo2-wave 3 :lfo2-rate 0x11 :lfo2-depth 0x22 :lfo2-dest 2
   :unison-enabled 1 :unison-detune 0x80})

(def opl
  (zipmap [:op-mult-0 :op-mult-1 :op-ksl-tl-0 :op-ksl-tl-1 :op-ar-dr-0 :op-ar-dr-1
           :op-sl-rr-0 :op-sl-rr-1 :op-wave-0 :op-wave-1 :feedback-algo]
          [0x21 0x01 0x1F 0x00 0xF2 0xF4 0x52 0x25 0x00 0x01 0x0E]))

(def arp {:offsets [0 4 7 12 -12 -1 127 -128 0 0 0 0 0 0 0 0] :loop-start 2 :step-count 6})

;; Golden frames produced by patch-editor/tools/patch_editor.py builders.
(def g-sid-load (hex "f0 50 20 05 04 01 02 09 0a 05 00 00 00 08 00 07 0f 0f 00 09 00 07 01 00 00 02 03 00 04 00 00 01 00 05 02 00 00 02 00 02 00 03 01 01 02 02 00 02 00 01 08 00 f7"))
(def g-opl-load (hex "f0 50 23 1f 02 01 00 01 01 0f 00 00 0f 02 0f 04 05 02 02 05 00 00 00 01 00 0e f7"))
(def g-arp-load (hex "f0 50 27 0f 00 00 00 04 00 07 00 0c 0f 04 0f 0f 07 0f 08 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 00 02 00 06 f7"))

(deftest golden-load-frames
  (is (= g-sid-load (pt/patch-load-frame :sid 5 sid)))
  (is (= g-opl-load (pt/patch-load-frame :fmopl 31 opl)))
  (is (= g-arp-load (pt/patch-load-frame :arp 15 arp))))

(deftest golden-request-frames
  (is (= (hex "f0 50 21 05 f7") (pt/patch-dump-frame :sid 5)))
  (is (= (hex "f0 50 24 02 f7") (pt/patch-dump-frame :fmopl 2)))
  (is (= (hex "f0 50 28 0f f7") (pt/patch-dump-frame :arp 15)))
  (is (= (hex "f0 50 2a 03 07 f7") (pt/patch-capture-frame :sid 3 7)))
  (is (= (hex "f0 50 2b 0f 09 f7") (pt/patch-capture-frame :fmopl 15 9))))

(deftest frame-sizes
  (is (= [53 27 41] (map pt/frame-size [:sid :fmopl :arp])))
  (is (= 53 (count g-sid-load)))
  (is (= 27 (count g-opl-load)))
  (is (= 41 (count g-arp-load))))

(deftest data-round-trip
  (doseq [[k i d] [[:sid 5 sid] [:fmopl 31 opl] [:arp 15 arp]]]
    (let [data-frame (pt/patch-data-frame k i d)]
      (is (= {:index i :data d} (pt/parse-patch-data k data-frame)) (name k))
      (is (= k (pt/detect-kind data-frame)))
      (testing "LOAD frames parse too"
        (is (= {:index i :data d} (pt/parse-patch-data k (pt/patch-load-frame k i d))))))))

(deftest arp-negative-offsets-two-complement
  (let [f (pt/patch-load-frame :arp 0 arp)]
    (is (= [0x0F 0x04] (subvec f (+ 4 (* 2 4)) (+ 6 (* 2 4)))))
    (is (= -128 (get-in (pt/parse-patch-data :arp f) [:data :offsets 7])))))

(deftest validation
  (is (nil? (pt/validate-patch :sid sid)))
  (is (= {:reason :out-of-range :field :filter-cutoff}
         (pt/validate-patch :sid (assoc sid :filter-cutoff 2048))))
  (is (= {:reason :out-of-range :field :resonance} (pt/validate-patch :sid (assoc sid :resonance 16))))
  (is (= {:reason :missing-field :field :lfo-wave} (pt/validate-patch :sid (dissoc sid :lfo-wave))))
  (is (= {:reason :bad-value :field :lfo-rate} (pt/validate-patch :sid (assoc sid :lfo-rate 1.5))))
  (is (= {:reason :unknown-field :field :zzz} (pt/validate-patch :sid (assoc sid :zzz 1))))
  (is (= {:reason :out-of-range :field :op-mult-0} (pt/validate-patch :fmopl (assoc opl :op-mult-0 256))))
  (is (= {:reason :out-of-range :field :offsets}
         (pt/validate-arp (assoc arp :offsets (assoc (:offsets arp) 0 128)))))
  (is (= {:reason :bad-offsets :field :offsets} (pt/validate-arp (assoc arp :offsets [1 2]))))
  (is (= {:reason :out-of-range :field :step-count} (pt/validate-arp (assoc arp :step-count 17))))
  (is (= {:reason :out-of-range :field :loop-start} (pt/validate-arp (assoc arp :loop-start 6))))
  (is (nil? (pt/validate-arp (assoc arp :step-count 0 :loop-start 0))))
  (testing "index and channel"
    (is (nil? (pt/validate-index :sid 31)))
    (is (= :bad-index (pt/validate-index :sid 32)))
    (is (= :bad-index (pt/validate-index :arp 16)))
    (is (= :bad-channel (pt/validate-channel 16)))))

(deftest builders-throw-on-refusal
  (is (= :out-of-range (:reason (ex-data (try (pt/patch-load-frame :sid 0 (assoc sid :resonance 99))
                                              (catch Exception e e))))))
  (is (= :bad-index (:reason (ex-data (try (pt/patch-dump-frame :fmopl 32) (catch Exception e e))))))
  (is (= :no-capture (:reason (ex-data (try (pt/patch-capture-frame :arp 0 0) (catch Exception e e))))))
  (is (= :bad-channel (:reason (ex-data (try (pt/patch-capture-frame :sid 16 0) (catch Exception e e)))))))

(deftest data-refusals
  (let [ok (pt/patch-data-frame :sid 1 sid)]
    (is (nil? (pt/data-frame-error :sid ok)))
    (is (= :bad-length (pt/data-frame-error :sid (pop ok))))
    (is (= :bad-length (pt/data-frame-error :sid (subvec ok 0 36))))
    (is (= :bad-header (pt/data-frame-error :sid (assoc ok 2 0x25))))
    (is (= :bad-index (pt/data-frame-error :sid (assoc ok 3 32))))
    (is (= :bad-terminator (pt/data-frame-error :sid (assoc ok 52 0))))
    (is (= :bad-nibble (pt/data-frame-error :sid (assoc ok 10 0x10))))
    (is (nil? (pt/parse-patch-data :sid (assoc ok 10 0x10))))))

(deftest lenient-decode
  (testing "board values outside the editor ranges decode untouched"
    (let [f (pt/patch-data-frame :sid 0 sid)
          bad (assoc f 4 0x0F 5 0x0F)]
      (is (= 255 (get-in (pt/parse-patch-data :sid bad) [:data :tmpl-contr]))))))

(deftest arp-normalize-matches-firmware-clamp
  (is (= 0 (:loop-start (pt/normalize-arp (assoc arp :loop-start 9)))))
  (is (= 2 (:loop-start (pt/normalize-arp arp))))
  (is (= 16 (:step-count (pt/normalize-arp (assoc arp :step-count 200)))))
  (is (= 9 (:loop-start (pt/normalize-arp (assoc arp :step-count 0 :loop-start 9))))))

(deftest split-frames-rules
  (let [a (pt/patch-dump-frame :sid 1) b (pt/patch-dump-frame :arp 2)]
    (is (= [a b] (pt/split-frames (concat [1 2] a [9] b [0xF0 1 2]))))
    (is (= [] (pt/split-frames [])))))

;; Files

(deftest json-round-trip
  (doseq [[k d] [[:sid sid] [:fmopl opl] [:arp arp]]]
    (let [text (files/patch-json k d :name "lead")
          m    (json/read-str text)]
      (is (= "usbsid-patch" (get m "format")))
      (is (= 1 (get m "version")))
      (is (= (name k) (get m "kind")))
      (is (= {:kind k :data d :name "lead"} (files/parse-patch-json text)) (name k))))
  (testing "wire names"
    (is (= 0x41 (get-in (json/read-str (files/patch-json :sid sid)) ["patch" "tmpl_contr"])))
    (is (= 6 (get-in (json/read-str (files/patch-json :arp arp)) ["patch" "step_count"])))))

(deftest json-refusals
  (is (= {:error :bad-json} (files/parse-patch-json "{nope")))
  (is (= {:error :not-a-patch} (files/parse-patch-json "[1]")))
  (is (= {:error :not-a-patch} (files/parse-patch-json "{\"format\":\"usbsid-ccmap\",\"version\":1,\"patch\":{}}")))
  (is (= {:error :bad-kind}
         (files/parse-patch-json "{\"format\":\"usbsid-patch\",\"version\":1,\"kind\":\"x\",\"patch\":{}}")))
  (let [m (json/read-str (files/patch-json :sid sid))
        txt (fn [m] (json/write-str m))]
    (is (= {:error :out-of-range :field :resonance}
           (files/parse-patch-json (txt (assoc-in m ["patch" "resonance"] 99)))))
    (is (= {:error :missing-field :field :bend-range}
           (files/parse-patch-json (txt (update m "patch" dissoc "bend_range")))))
    (is (= {:error :unknown-field :field :extra}
           (files/parse-patch-json (txt (assoc-in m ["patch" "extra"] 1)))))
    (is (thrown? clojure.lang.ExceptionInfo (files/patch-json :sid (assoc sid :resonance 99))))))

(deftest syx-round-trip
  (let [items [{:kind :sid :index 5 :data sid} {:kind :fmopl :index 31 :data opl}
               {:kind :arp :index 15 :data arp}]
        bs    (files/syx-bytes items)]
    (is (= (+ 53 27 41) (alength bs)))
    (is (= {:items items :skipped 0} (files/parse-syx bs)))
    (testing "LOAD frames and junk are handled"
      (let [junk (concat (pt/patch-load-frame :fmopl 3 opl) [0xF0 0x50 0x10 0xF7])]
        (is (= {:items [{:kind :fmopl :index 3 :data opl}] :skipped 1}
               (files/parse-syx (byte-array (map unchecked-byte junk)))))))
    (is (= {:error :no-patch-frames} (files/parse-syx (byte-array 0))))))
