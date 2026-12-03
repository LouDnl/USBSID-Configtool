(ns usbsid.sid.armsid-plan-test
  "ARMSID filter encoding, plans and whitelist"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.sid.armsid-plan :as plan]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.items :as items]))

(deftest filter-encoding
  (is (= [0x89 0x80 0x87] (map #(plan/encode-filter 0 %) [0 7 14])))
  (is (= [0x9F 0x90 0x91] (map #(plan/encode-filter 1 %) [0 1 2])))
  (is (= [0xAD 0xA0 0xA3] (map #(plan/encode-filter 2 %) [0 3 6])))
  (is (= [0xBD 0xB0 0xB3] (map #(plan/encode-filter 3 %) [0 3 6]))))

(defn- filters [p q] (mapv #(plan/decode-filter % p q) (range 4)))

(deftest filter-decoding
  (is (= [7 1 3 3] (filters 0x00 0x00)))
  (is (= [0 2] (subvec (filters 0x91 0x00) 0 2)))
  (is (= [0 2] (subvec (filters 0x00 0xDF) 2 4)))
  (is (= [6 1] (subvec (filters 0xF0 0x00) 0 2)))
  (testing "outside the item range"
    (is (nil? (plan/decode-filter 1 0x05 0)))
    (is (nil? (plan/decode-filter 2 0 0x70)))))

(deftest encode-decode-round-trip
  (doseq [{:keys [item] [lo hi] :range} plan/filter-items
          v (range lo (inc hi))
          :let [nibble (bit-and 15 (plan/encode-filter item v))
                byte   (if (even? item) (bit-shift-left nibble 4) nibble)]]
    (is (= v (plan/decode-filter item byte byte)) [item v])))

(deftest values-of-an-image
  (is (= {:type 1 :strength-6581 7 :lowest-6581 1 :central-8580 3 :lowest-8580 3
          :fw-version "2.17"}
         (plan/values {:type 0x38 :p 0 :q 0 :major 2 :minor 17})))
  (testing "unknown bytes are left out"
    (is (= {:strength-6581 7 :central-8580 3 :lowest-8580 3}
           (plan/values {:type 0x37 :p 0x05 :q 0})))))

(deftest filter-items-outside-their-range
  (is (= (str "6581 lowest filter freq stores nibble $2 (signed +2) outside its range "
              "-1..+1, the vendor configurator shows 215 Hz")
         (plan/filter-note {:p 0xA2 :q 0x0D})))
  (is (nil? (:lowest-6581 (plan/values {:p 0xA2 :q 0x0D}))))
  (is (re-find #"; 8580 central filter freq stores nibble \$4 \(signed \+4\) outside its range -3\.\.\+3, the vendor configurator shows 6 kHz$"
               (plan/filter-note {:p 0x02 :q 0x40})))
  (testing "a negative nibble and the strength range"
    (is (= (str "6581 filter strength stores nibble $8 (signed -8) outside its range "
                "-7..+7, the vendor configurator shows Average; "
                "8580 lowest filter freq stores nibble $C (signed -4) outside its range "
                "-3..+3, the vendor configurator shows 100 Hz")
           (plan/filter-note {:p 0x80 :q 0x0C}))))
  (is (nil? (plan/filter-note {:p 0 :q 0})))
  (is (nil? (plan/filter-note {})))
  (testing "a write refuses a filter state outside the range"
    (is (:error (plan/try-write-plan {:p 0xA2 :q 0x0D} {:strength-6581 3})))))

(deftest read-plan-steps
  (is (= {:enter [[:w 0x1D 0x53 6] [:w 0x1E 0x49 6] [:w 0x1F 0x44 6] [:ms 10]
                  [:r 0x1B 4] [:expect 0x4E] [:r 0x1C 4] [:expect 0x4F]]
          :body  [[:w 0x1F 0x46 6] [:w 0x1E 0x49 6] [:ms 2] [:r 0x1B 4 :type]
                  [:w 0x1F 0x48 6] [:w 0x1E 0x49 6] [:ms 10]
                  [:r 0x1B 4 :p] [:r 0x1C 4 :q]
                  [:w 0x1F 0x56 6] [:w 0x1E 0x49 6] [:ms 2]
                  [:r 0x1B 4 :major] [:r 0x1C 4 :minor]]
          :exit  [[:w 0x1D 0x00 6]]}
         (plan/read-plan)))
  (is (nil? (bus/validate-plan (plan/read-plan))))
  (is (= {:error "incomplete reply"} (plan/decode-read {:type 0x36 :p 0}))))

(defn- cmd [arg] [[:w 0x1F arg 6] [:w 0x1E 0x45 6] [:ms 10]])

(deftest write-plan-steps
  (let [old   {:type 0x36 :p 0 :q 0 :major 2 :minor 0}
        p     (plan/write-plan old {:strength-6581 3})
        query [[:w 0x1F 0x48 6] [:w 0x1E 0x49 6] [:ms 10]]]
    (is (= (:enter (plan/read-plan)) (:enter p)))
    (is (= (vec (concat query
                        [[:r 0x1B 4] [:expect 0] [:r 0x1C 4] [:expect 0]]
                        (mapcat cmd [0x8C 0x90 0xA0 0xB0 0xC0])
                        query
                        [[:r 0x1B 4 [:post :p]] [:r 0x1C 4 [:post :q]]]))
           (:body p)))
    (is (= [[:w 0x1D 0x00 6]] (:exit p)))
    (is (nil? (bus/validate-plan p)))))

(deftest every-value-builds-a-valid-plan
  (doseq [{:keys [id] [lo hi] :range} plan/filter-items
          v (range lo (inc hi))]
    (let [p (plan/write-plan {:p 0 :q 0} {id v})]
      (is (nil? (bus/validate-plan p)))
      (is (nil? (plan/check-plan p))))))

(deftest write-refusals
  (let [err (fn [old wishes] (:error (plan/try-write-plan old wishes)))]
    (is (re-find #"nothing to write" (err {:p 0 :q 0} {})))
    (is (re-find #"read only" (err {:p 0 :q 0} {:type 1})))
    (is (re-find #"outside" (err {:p 0 :q 0} {:lowest-6581 3})))
    (is (re-find #"unknown item" (err {:p 0 :q 0} {:map0 1})))
    (is (re-find #"not understood" (err {:p 0x05 :q 0} {:strength-6581 3})))
    (is (re-find #"not understood" (err {} {:strength-6581 3})))))

(deftest wish-repairs-an-item-outside-its-range
  (let [old {:p 0xA2 :q 0x0D}
        r   (plan/try-write-plan old {:lowest-6581 1})]
    (is (nil? (:error r)))
    (is (= [1 1 3 0] (:want r)))
    (is (= (vec (mapcat cmd [0x8A 0x90 0xA0 0xBD 0xC0]))
           (subvec (get-in r [:plan :body]) 7 22)))
    (is (nil? (bus/validate-plan (:plan r)))))
  (testing "an item outside its range that no wish replaces stays refused"
    (is (re-find #"not understood"
                 (:error (plan/try-write-plan {:p 0xA2 :q 0x0D} {:lowest-8580 0}))))))

(deftest whitelist
  (let [p    (plan/read-plan)
        with (fn [& s] (update p :body into s))]
    (is (nil? (plan/check-plan p)))
    (testing "flash save and type command"
      (is (some? (plan/check-plan (with [:w 0x1F 0xCF 6]))))
      (is (some? (plan/check-plan (with [:w 0x1F 0x36 6]))))
      (is (some? (plan/check-plan (with [:w 0x1F 0x46 6] [:w 0x1E 0x45 6])))))
    (testing "other registers and a missing exit"
      (is (some? (plan/check-plan (with [:w 0x18 0x0F 6]))))
      (is (some? (plan/check-plan (assoc p :exit [])))))))

;;; ARM2SID emulation mode and address map

(defn- mem-q [arg q & gap]
  (concat [[:w 0x1F arg 6] [:w 0x1E 0x4D 6] [:ms 1]
           [:r 0x1B 4 [:mem q :p]] [:r 0x1C 4 [:mem q :q]]]
          gap))

(deftest arm2sid-read-plan-steps
  (let [plain (plan/read-plan)
        p     (plan/read-plan :arm2sid 1)]
    (is (= (:enter plain) (:enter p)))
    (is (= (:exit plain) (:exit p)))
    (testing "memory queries after all other queries"
      (is (= (vec (concat (:body plain)
                          (mem-q 0x4D :m)
                          (mem-q 0x58 :x [:ms 10])
                          (mem-q 0x4C :l [:ms 10])
                          (mem-q 0x48 :h)))
             (:body p))))
    (is (nil? (bus/validate-plan p)))
    (is (nil? (plan/check-plan p :arm2sid)))
    (testing "SID 2 and ARMSID send no memory command"
      (is (= plain (plan/read-plan :arm2sid 2)))
      (is (= plain (plan/read-plan :armsid 1))))
    (testing "the mode plan holds the four memory queries"
      (is (= (vec (concat (mem-q 0x4D :m)
                          (mem-q 0x58 :x [:ms 10])
                          (mem-q 0x4C :l [:ms 10])
                          (mem-q 0x48 :h)))
             (vec (:body (plan/emulation-plan)))))
      (is (nil? (plan/check-plan (plan/emulation-plan) :arm2sid))))))

(def ^:private memory-writes
  "Every `$1f` value besides the four queries: map writes under command `M`."
  (remove #{0x4D 0x58 0x4C 0x48} (range 0x100)))

(deftest memory-command-guard
  (let [base (plan/read-plan)
        with (fn [& steps]
               (plan/check-plan (update base :body into steps) :arm2sid))
        m    [:w 0x1E 0x4D 6]]
    (testing "the four query arguments pass in both write orders"
      (doseq [a [0x4D 0x58 0x4C 0x48]]
        (is (nil? (with [:w 0x1F a 6] m)) a)
        (is (nil? (with [:w 0x1F 0x48 6] m [:w 0x1F a 6])) a)))
    (testing "argument before the command"
      (is (every? #(some? (with [:w 0x1F % 6] m)) memory-writes))
      (is (some? (plan/check-plan {:enter [m] :body [] :exit plan/exit-steps}
                                  :arm2sid))))
    (testing "argument while the command is selected"
      (is (every? #(some? (with [:w 0x1F 0x4C 6] m [:w 0x1F % 6])) memory-writes))
      (testing "also after a delay, a read and a new enter letter"
        (is (some? (with [:w 0x1F 0x4C 6] m [:ms 1] [:r 0x1B 4]
                         [:w 0x1D 0x53 6] [:w 0x1F 0xC0 6])))))
    (testing "query and set command with a memory argument"
      (doseq [a [0x4D 0x58 0x4C] c [0x49 0x45]]
        (is (some? (with [:w 0x1F a 6] [:w 0x1E c 6])) [a c])))
    (testing "ARMSID takes neither the command nor its arguments"
      (is (some? (plan/check-plan (plan/read-plan :arm2sid 1))))
      (doseq [a [0x4D 0x58 0x4C]]
        (is (some? (plan/check-plan (update base :body conj [:w 0x1F a 6]))) a))
      (is (some? (plan/check-plan
                  (update base :body into [[:w 0x1F 0x48 6] m])))))))

(deftest memory-items-are-never-written
  (doseq [{:keys [id]} plan/memory-items]
    (is (re-find #"unknown item"
                 (:error (plan/try-write-plan {:p 0 :q 0} {id 0})))
        id))
  (is (not-any? #(= 0x4D (nth % 2 nil))
                (filter #(= [:w 0x1E] (take 2 %))
                        (:body (plan/write-plan {:p 0 :q 0} {:strength-6581 3}))))))

(defn- image
  "Return an image of the memory reply bytes."
  [m x l h]
  {:mem {:m m :x x :l l :h h}})

(defn- row-texts [img]
  (into {} (map (juxt :id :text)) (plan/memory-rows img)))

(deftest memory-decode
  (testing "socket and SFX+SID show SID/1 SID L and SID/2 SFX"
    (is (= {:emulation "SFX+SID" :ntsc-fm-ref "NTSC" :downmix "On"
            :connection "Socket" :map0 "SID L" :map4 "SFX"}
           (row-texts (image [0x06 0] [0x01 0x01] [0x21 0x43] [0x10 0x32])))))
  (testing "wire and SID show the stored map"
    (is (= {:map0 "SID L" :map1 "SID R" :map2 "SFX" :map3 "SID M" :map4 "None"
            :map5 "SID L" :map6 "SID R" :map7 "SFX"}
           (select-keys (row-texts (image [0x00 0] [0x01 0x00] [0x21 0x43] [0x10 0x32]))
                        [:map0 :map1 :map2 :map3 :map4 :map5 :map6 :map7]))))
  (is (= ["Emulation mode" "map0 $D400" "map7 $DF20"]
         (mapv :label (map #(nth (plan/memory-rows (image [0 0] [0 0] [0 0] [0 0])) %)
                           [0 4 11]))))
  (testing "emulation mode 3 reads as SFX"
    (is (= 1 (plan/emulation-mode (image [0x03 0] [0 0] [0 0] [0 0])))))
  (testing "a map nibble outside the names shows None like the vendor view"
    (is (= "None" (:map1 (row-texts (image [0 0] [0 0] [0x50 0] [0 0])))))
    (is (= "unknown($05)" (:map1 (row-texts (image [0x45 0] [0 0] [0x50 0] [0 0]))))))
  (testing "error replies"
    (let [t (row-texts (image [0x45 0] [0x45 0x52] [0x45 0x52] [0x45 0x00]))]
      (is (= "unknown($45)" (:emulation t) (:ntsc-fm-ref t) (:downmix t) (:map0 t)))
      (is (= "unknown($52)" (:connection t) (:map2 t)))
      (is (= "SID M" (:map5 t)) "E without R is a reply outside the M query"))
    (is (nil? (plan/emulation-mode (image [0x45 0] [0 0] [0 0] [0 0])))))
  (is (= [] (plan/memory-rows {:type 0x36}))))

(deftest decode-read-keeps-the-memory-replies
  (let [tags {:type 0x36 :p 0 :q 0 :major 3 :minor 12}]
    (is (= {:image tags} (plan/decode-read tags)))
    (is (= {:image (assoc tags :mem {:m [1 0]})}
           (plan/decode-read (assoc tags [:mem :m :p] 1 [:mem :m :q] 0))))))

(def ^:private board
  "Replies of the board: SFX+SID, socket, stored sid-l sid-r sid-m none sid-r."
  (image [0x02 0x80] [0x00 0x01] [0x21 0x04] [0x02 0x00]))

(deftest vendor-view-of-the-map
  (let [shown (fn [mode socket]
                (mapv :text (drop 4 (plan/memory-rows
                                     (image [mode 0] [0 socket] [0x21 0x04]
                                            [0x02 0x00])))))]
    (is (= ["SID L" "SID R" "SID M" "None" "SID R" "None" "None" "None"] (shown 0 0)))
    (is (= ["SID L" "SID R"] (shown 0 1)))
    (is (= ["SID L" "SID R" "SID M" "None" "SID R" "None" "SFX" "SFX"] (shown 1 0)))
    (is (= ["SID L" "SFX"] (shown 1 1)))
    (is (= ["SID L" "None" "None" "None" "None" "None" "SFX" "SFX"] (shown 2 0)))
    (is (= ["SID L" "SFX"] (shown 2 1)))
    (is (= (shown 1 1) (shown 3 1)) "mode 3 reads as SFX"))
  (testing "socket lists the two sockets, wire lists the addresses"
    (let [labels (fn [socket]
                   (mapv :label (drop 4 (plan/memory-rows
                                         (image [0 0] [0 socket] [0 0] [0 0])))))]
      (is (= ["SID/1 (map0)" "SID/2 (map4)"] (labels 1)))
      (is (= "map1 $D420" (second (labels 0))))
      (is (= 8 (count (labels 0))))))
  (testing "$D400 storing SID R or SID M shows SID L outside mode SID"
    (is (= "SID L" (:map0 (row-texts (image [1 0] [0 0] [0x02 0] [0 0])))))
    (is (= "SID L" (:map0 (row-texts (image [1 0] [0 0] [0x04 0] [0 0])))))
    (is (= "SID M" (:map0 (row-texts (image [0 0] [0 0] [0x04 0] [0 0]))))))
  (is (= "SID L" (:map0 (row-texts board))))
  (is (= "SFX" (:map4 (row-texts board)))))

(deftest memory-note
  (is (= (str "the chip stores map1=sid-r map2=sid-m map4=sid-r, the values above are "
              "the vendor configurator view of emulation mode sfx+sid on pin connection "
              "socket")
         (plan/memory-note board)))
  (is (= (str "the chip stores map6=none map7=none, the values above are the vendor "
              "configurator view of emulation mode sfx on pin connection wire; unused in "
              "emulation mode sfx: downmix map0 map1 map2 map3 map4 map5")
         (plan/memory-note (image [1 0] [0 0] [0x21 0x04] [0x02 0x00]))))
  (testing "a slot showing its stored value is not named"
    (is (nil? (plan/memory-note (image [2 0] [0 1] [0x01 0] [0x03 0])))))
  (testing "an unnamed nibble shows its value"
    (is (re-find #"map6=\$07" (plan/memory-note (image [2 0] [0 0] [0x01 0] [0 0x07])))))
  (testing "error replies"
    (is (nil? (plan/memory-note (image [0x45 0] [0 0] [0 0] [0 0]))))
    (is (nil? (plan/memory-note (image [1 0] [0x45 0x52] [0 0] [0 0]))))))

(deftest silent-right-channel
  (is (= (str "ARM2SID emulation mode reads sfx+sid on pin connection socket: the vendor "
              "configurator shows SID/1 (map0) sid-l and SID/2 (map4) sfx, SID/2 is the "
              "other socket and SID 2 of this socket has no SID, this session wrote "
              "nothing. Use SID 1")
         (plan/right-channel-text board)))
  (let [left (fn [m] {:mem {:m [m 0]}})]
    (is (= (str "ARM2SID emulation mode reads sfx: no SID answers on the SID 2 "
                "(right) channel in this mode, this session wrote nothing. Use SID 1")
           (plan/right-channel-text (left 1))))
    (is (re-find #"reads sfx\+sid:" (plan/right-channel-text (left 2))))
    (is (nil? (plan/right-channel-text (left 0))))
    (is (nil? (plan/right-channel-text (left 0x45))))
    (is (nil? (plan/right-channel-text {:mem {}}))))
  (is (plan/identity-failed? {:ok false :stage :enter :error "expect failed at $1B"}))
  (is (not (plan/identity-failed? {:ok false :stage :enter :error "read timeout"})))
  (is (not (plan/identity-failed? {:ok false :stage :body :error "expect failed"}))))

(def ^:private cs2-text-start "ARM2SID socket 2 has no config endpoint: the map read through socket 1 SID 1 ")

(deftest roles-behind-cs2
  (testing "socket, SFX+SID: SFX in map4"
    (is (= {3 [4]} (plan/cs2-roles board))))
  (testing "socket, SID: the stored SID role of map4, none without one"
    (is (= {2 [4]} (plan/cs2-roles (image [0 0] [0 1] [0x21 0x04] [0x02 0x00]))))
    (is (= {} (plan/cs2-roles (image [0 0] [0 1] [0x21 0x04] [0x00 0x00])))))
  (testing "wire, SID: map4 to map7"
    (is (= {1 [4 7] 2 [5]} (plan/cs2-roles (image [0 0] [0 0] [0x21 0x00] [0x21 0x10])))))
  (testing "wire, SFX+SID: SFX in map6 and map7"
    (is (= {3 [6 7]} (plan/cs2-roles (image [2 0] [0 0] [0x21 0x00] [0x21 0x10])))))
  (testing "wire, SFX: the dimmed SID slots are no roles"
    (is (= {3 [6 7]} (plan/cs2-roles (image [1 0] [0 0] [0x21 0x00] [0x21 0x10])))))
  (testing "an unknown or error map has none"
    (is (= {} (plan/cs2-roles (image [0x45 0] [0 1] [0x21 0x04] [0x02 0x00]))))
    (is (= {} (plan/cs2-roles {:mem {}})))))

(deftest cs2-refusal-text
  (testing "socket 2 names the role"
    (is (= (str cs2-text-start
                "(pin connection socket, emulation mode sfx+sid) places sfx (map4) on CS2, the "
                "chip select of the second socket, and an adapter in socket 2 carries only CS2 "
                "and an address. Configure the chip through socket 1 SID 1, nothing was written")
           (plan/cs2-refusal board 2 1)))
    (is (some? (plan/cs2-refusal board 2 2))))
  (testing "SID 1 of socket 1 sits on CS1"
    (is (nil? (plan/cs2-refusal board 1 1))))
  (testing "SID 2 of socket 1 has no pin on socket"
    (is (re-find #"^ARM2SID socket 1 SID 2 has no config endpoint:" (plan/cs2-refusal board 1 2))))
  (testing "no role behind CS2 keeps the generic failure"
    (let [none (image [0 0] [0 1] [0x21 0x04] [0x00 0x00])]
      (is (nil? (plan/cs2-refusal none 2 1)))
      (is (nil? (plan/cs2-refusal none 1 2)))))
  (testing "wire, SID: several roles, SID 2 of socket 1 reachable with a SID role in map1"
    (let [wire (image [0 0] [0 0] [0x21 0x00] [0x21 0x10])]
      (is (re-find #"emulation mode sid\) places sid-l \(map4, map7\), sid-r \(map5\) on CS2"
                   (plan/cs2-refusal wire 2 1)))
      (is (nil? (plan/cs2-refusal wire 1 2)))
      (is (some? (plan/cs2-refusal (image [0 0] [0 0] [0x01 0x00] [0x21 0x10]) 1 2)))))
  (testing "wire, SFX+SID: SID 2 of socket 1 sits behind SFX"
    (is (re-find #"places sfx \(map6, map7\) on CS2"
                 (plan/cs2-refusal (image [2 0] [0 0] [0x21 0x00] [0x21 0x10]) 1 2))))
  (testing "no map gives no refusal"
    (is (nil? (plan/cs2-refusal {:mem {}} 2 1)))))

(deftest verify
  (let [old {:type 0x36 :p 0 :q 0}
        want (:want (plan/try-write-plan old {:strength-6581 3}))]
    (is (= [3 1 3 3] want))
    (is (= {:ok true :after {:type 0x36 :p 0xC0 :q 0} :mismatches []}
           (plan/verify-write old {[:post :p] 0xC0 [:post :q] 0} want)))
    (let [r (plan/verify-write old {[:post :p] 0 [:post :q] 0} want)]
      (is (false? (:ok r)))
      (is (= ["6581 filter strength wrote Galway-, read Average"] (:mismatches r))))))

(deftest pending-drops-equal-and-read-only-entries
  (is (= {2 {:lowest-8580 0}}
         (items/pending plan/items plan/values
                        {1 {:strength-6581 7 :type 1} 2 {:lowest-8580 0} 3 {:lowest-8580 0}}
                        {1 {:p 0 :q 0} 2 {:p 0 :q 0}}))))
