;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; driver_clone_test.clj (Configtool)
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


(ns usbsid.driver-clone-test
  "Clone chip driver wrappers, status texts, caps parse, bus io adapter and
  gate refusals with every Java call redefined"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.driver :as driver]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.fpgasid :as fpgasid]
   [usbsid.state :as state])
  (:import
   [usbsid Config$CloneCaps Config$CloneResult]))

;;; Helpers

(defn- ub
  "Return the unsigned values of byte array `pkt`, a write packet trimmed to
  its used bytes."
  [^bytes pkt]
  (let [v   (mapv #(bit-and (long %) 0xFF) pkt)
        hdr (first v)]
    (if (= 0x80 (bit-and hdr 0xC0))
      (subvec v 0 (inc (bit-and hdr 0x3F)))
      v)))

(defn- caps
  "Build a real CloneCaps: chip type, SID type mask, 8580 and 6581 variant
  masks, persistence, flags, status."
  [chip types v8580 v6581 persist flags status]
  (Config$CloneCaps. (int chip) (int types) (int v8580) (int v6581)
                     (int persist) (int flags) (int status)))

(def armsid-caps (caps 3 0x0C 0x01 0x03 2 0x39 0))

(defn- config
  [chip & {:keys [need-confirmation mirrored enabled]
           :or   {enabled true}}]
  {:need-confirmation (boolean need-confirmation)
   :mirrored          (boolean mirrored)
   :socket-one        {:enabled enabled :dualsid false :chiptype chip
                       :sid1 {:addr 0x00} :sid2 {:addr 0x20}}
   :socket-two        {:enabled true :dualsid false :chiptype :real
                       :sid1 {:addr 0x40} :sid2 {:addr 0x60}}})

(def armsid-plan
  (bus/plan [[:w 0x1d 0x53 6] [:w 0x1e 0x49 6] [:w 0x1f 0x44 6]
             [:ms 10] [:r 0x1b 4] [:expect 0x4E]]
            []
            [[:w 0x1d 0x00 6]]))

(defn- run-board
  "Call `(f calls)` with the Java calls redefined and `state/*state` set up.
  Options: `:cached` features in state (default 0x02), `:live` features of
  a board read (default the cached value), `:fw`, `:config`, `:caps`,
  `:ack` (byte, nil = no reply, :throw), `:reads` (queue for reads),
  `:set-result`, `:sync-result`, `:connected`. Return `(f calls)`; `calls`
  is an atom of `[kind & args]` vectors."
  [{:keys [cached live fw config caps ack reads set-result sync-result connected]
    :or   {cached 0x02 fw "0.9.1" ack 0 connected true}}
   f]
  (let [calls (atom [])
        rec   (fn [& a] (swap! calls conj (vec a)))
        q     (atom (seq (or reads [0])))
        orig  @state/*state]
    (try
      (swap! state/*state assoc
             :connection {:fw-version fw :features cached}
             :config config
             :log [])
      (with-redefs [driver/drv-atom         (atom :board)
                    driver/connected?       (fn [] connected)
                    driver/jv-features      (fn [] (rec :features) (if (some? live) live (or cached -1)))
                    driver/jv-caps          (fn [s n] (rec :caps s n) caps)
                    driver/jv-set-sidtype   (fn [s n t v] (rec :set s n t v) set-result)
                    driver/jv-sync          (fn [m] (rec :sync m) sync-result)
                    driver/jv-configack     (fn [] (rec :ack)
                                              (cond (= :throw ack) (throw (ex-info "usb" {}))
                                                    (nil? ack) nil
                                                    :else (byte-array [ack])))
                    driver/jv-read          (fn [a] (rec :read a)
                                              (let [v (first @q)] (swap! q next) v))
                    driver/jv-async-write   (fn [p] (rec :packet (ub p)))
                    driver/sleep-ms         (fn [ms] (rec :sleep ms))]
        (f calls))
      (finally (reset! state/*state orig)))))

(defn- kinds [calls] (mapv first calls))

(defn- bus-traffic? [calls]
  (boolean (some #{:packet :read :sleep} (kinds calls))))

;;; Status text, features

(deftest status-texts
  (testing "all nine CloneStatus codes have their own text"
    (let [texts (map driver/clone-status->text (range 9))]
      (is (every? string? texts))
      (is (every? seq texts))
      (is (= 9 (count (set texts))))))
  (testing "nil is firmware without clone commands or no reply"
    (is (re-find #"no clone chip commands or sent no reply" (driver/clone-status->text nil))))
  (testing "codes outside the table"
    (is (= "Not selected" (driver/clone-status->text 0xFF)))
    (is (= "Unknown clone status 42" (driver/clone-status->text 42)))))

(deftest clone-supported-bits
  (testing "bit 0x02 decides"
    (doseq [f [0x02 0x03 0x06 0x12 0xFF]]
      (is (true? (driver/clone-supported? f)) (str f)))
    (doseq [f [0x00 0x01 0x04 0xFD 0xFC]]
      (is (false? (driver/clone-supported? f)) (str f))))
  (testing "no integer in range is no support"
    (is (false? (driver/clone-supported? nil)))
    (is (false? (driver/clone-supported? -1)))
    (is (false? (driver/clone-supported? 256)))))

(deftest features-read
  (testing "the live value, 0 included"
    (is (= 0x82 (run-board {:live 0x82} (fn [_] (driver/features)))))
    (is (= 0 (run-board {:live 0} (fn [_] (driver/features)))))
    (is (true? (run-board {:live 0x02} (fn [_] (driver/clone-supported?)))))
    (is (false? (run-board {:live 0x01} (fn [_] (driver/clone-supported?))))))
  (testing "-1, an out of range value and a throw are nil"
    (is (nil? (run-board {:live -1} (fn [_] (driver/features)))))
    (is (nil? (run-board {:live 300} (fn [_] (driver/features)))))
    (is (nil? (run-board {} (fn [_]
                              (with-redefs [driver/jv-features (fn [] (throw (ex-info "x" {})))]
                                (driver/features)))))))
  (testing "no Java call below firmware 0.8.0"
    (let [calls (atom nil)]
      (is (nil? (run-board {:fw "0.7.7" :live 0x02}
                           (fn [c] (reset! calls c) (driver/features)))))
      (is (empty? @@calls)))))

;;; Caps

(deftest caps-parse
  (let [m (driver/parse-clone-caps armsid-caps)]
    (is (= 3 (:chip-type m)))
    (is (= :armsid (:chip m)))
    (is (= [:mos8580 :mos6581] (:sid-types m)))
    (is (= 1 (:variants-8580 m)))
    (is (= 3 (:variants-6581 m)))
    (is (= :explicit (:persistence m)))
    (is (= #{:sid-ok :set-type :read-type :save} (:flags m)))
    (is (= 0x39 (:flag-bits m)))
    (is (= 0 (:status m)))
    (is (true? (:ok m))))
  (testing "FMOpl bit, every flag, error status, unknown persistence"
    (let [m (driver/parse-clone-caps (caps 2 0x1C 0 0 7 0x7F 7))]
      (is (= [:mos8580 :mos6581 :fmopl] (:sid-types m)))
      (is (= #{:sid-ok :fm-per-sid :fm-no-verify :set-type :read-type :save :raw} (:flags m)))
      (is (= :unknown (:persistence m)))
      (is (= 7 (:status m)))
      (is (false? (:ok m)))))
  (testing "nil in, nil out"
    (is (nil? (driver/parse-clone-caps nil)))))

(deftest caps-read
  (testing "returns the parsed map"
    (is (= :armsid (:chip (run-board {:caps armsid-caps} (fn [_] (driver/clone-caps 1 1)))))))
  (testing "nil reply is nil"
    (is (nil? (run-board {:caps nil} (fn [_] (driver/clone-caps 1 1))))))
  (testing "bad socket or SID: nothing is sent"
    (let [calls (atom nil)]
      (is (= [nil nil]
             (run-board {:caps armsid-caps}
                        (fn [c] (reset! calls c) [(driver/clone-caps 0 1) (driver/clone-caps 1 3)]))))
      (is (empty? @@calls))))
  (testing "clone bit clear: refused before the Java call"
    (let [calls (atom nil)]
      (is (nil? (run-board {:cached 0x01 :caps armsid-caps}
                           (fn [c] (reset! calls c) (driver/clone-caps 1 1)))))
      (is (empty? @@calls))))
  (testing "a throw is nil"
    (is (nil? (run-board {} (fn [_]
                              (with-redefs [driver/jv-caps (fn [_ _] (throw (ex-info "x" {})))]
                                (driver/clone-caps 1 1))))))))

(deftest config-ack
  (is (true?  (run-board {:ack 0} (fn [_] (driver/config-acknowledged?)))))
  (is (false? (run-board {:ack 1} (fn [_] (driver/config-acknowledged?)))))
  (is (nil?   (run-board {:ack nil} (fn [_] (driver/config-acknowledged?)))))
  (is (nil?   (run-board {:ack :throw} (fn [_] (driver/config-acknowledged?)))))
  (is (nil?   (run-board {} (fn [_]
                              (with-redefs [driver/jv-configack (fn [] (byte-array 0))]
                                (driver/config-acknowledged?)))))))

;;; Set type and sync

(deftest set-sidtype
  (testing "ok reply"
    (let [r (run-board {:set-result (Config$CloneResult. 0 2 1 true)}
                       (fn [c] [@(driver/clone-set-sidtype! 1 2 2 1) @c]))]
      (is (= {:ok true :status 0 :type 2 :variant 1 :persisted true
              :message "Applied and verified"}
             (first r)))
      (is (= [[:set 1 2 2 1]] (second r)))))
  (testing "error status keeps its text"
    (let [r (run-board {:set-result (Config$CloneResult. 7 3 0 false)}
                       (fn [_] @(driver/clone-set-sidtype! 1 1 3 0)))]
      (is (false? (:ok r)))
      (is (= 7 (:status r)))
      (is (= (driver/clone-status->text 7) (:message r)))))
  (testing "no reply maps to the nil text"
    (let [r (run-board {:set-result nil} (fn [_] @(driver/clone-set-sidtype! 1 1 3 0)))]
      (is (false? (:ok r)))
      (is (nil? (:status r)))
      (is (= (driver/clone-status->text nil) (:message r)))))
  (testing "bad arguments: status 1, no Java call"
    (let [calls (atom nil)
          r     (run-board {:set-result (Config$CloneResult. 0 2 0 false)}
                           (fn [c] (reset! calls c) @(driver/clone-set-sidtype! 3 1 2 0)))]
      (is (= 1 (:status r)))
      (is (empty? @@calls))))
  (testing "clone bit clear: refused, no Java call, logged"
    (let [calls (atom nil)
          r     (run-board {:cached 0x00}
                           (fn [c] (reset! calls c) @(driver/clone-set-sidtype! 1 1 2 0)))]
      (is (false? (:ok r)))
      (is (= :no-clone-fw (:error r)))
      (is (empty? @@calls))))
  (testing "a throw becomes a map"
    (let [r (run-board {} (fn [_]
                            (with-redefs [driver/jv-set-sidtype (fn [& _] (throw (ex-info "usb gone" {})))]
                              @(driver/clone-set-sidtype! 1 1 2 0))))]
      (is (false? (:ok r)))
      (is (= :exception (:error r)))
      (is (re-find #"usb gone" (:message r)))))
  (testing "busy bus: refused without a Java call"
    (let [calls (atom nil)
          lock  bus/bus-lock]
      (.lock lock)
      (try
        (let [r (run-board {:set-result (Config$CloneResult. 0 2 0 false)}
                           (fn [c] (reset! calls c) @(driver/clone-set-sidtype! 1 1 2 0)))]
          (is (= :busy (:error r)))
          (is (empty? @@calls)))
        (finally (.unlock lock))))))

(deftest clone-sync
  (testing "all ok, unselected sockets allowed"
    (let [r (run-board {:sync-result (int-array [0 0 0xFF 0xFF])}
                       (fn [c] [@(driver/clone-sync! 1) @c]))]
      (is (true? (:ok (first r))))
      (is (= 0 (:status (first r))))
      (is (= [0 0 0xFF 0xFF] (:statuses (first r))))
      (is (= 4 (count (:messages (first r)))))
      (is (= [[:sync 1]] (second r)))))
  (testing "first failing code wins"
    (let [r (run-board {:sync-result (int-array [0 5 6 0xFF])}
                       (fn [_] @(driver/clone-sync! 0)))]
      (is (false? (:ok r)))
      (is (= 5 (:status r)))
      (is (= (driver/clone-status->text 5) (:message r)))))
  (testing "absent second SID is no failure"
    (let [r (run-board {:config (config :armsid) :sync-result (int-array [0 8 0xFF 0xFF])}
                       (fn [_] @(driver/clone-sync! 1)))]
      (is (true? (:ok r)))
      (is (= 0 (:status r)))
      (is (= [0 8 0xFF 0xFF] (:statuses r)))))
  (testing "disabled socket beside a synced one is no failure"
    (let [r (run-board {:config      (config :armsid :enabled false)
                        :sync-result (int-array [8 8 0 8])}
                       (fn [_] @(driver/clone-sync! 0)))]
      (is (true? (:ok r)))))
  (testing "any code of a disabled socket is no failure"
    (let [r (run-board {:config      (config :armsid :enabled false)
                        :sync-result (int-array [2 1 0 8])}
                       (fn [_] @(driver/clone-sync! 0)))]
      (is (true? (:ok r)))
      (is (= 0 (:status r)))))
  (testing "N/A second SID in dual mode is no failure"
    (let [cfg (-> (config :arm2sid)
                  (assoc-in [:socket-one :dualsid] true)
                  (assoc-in [:socket-one :sid2 :type] :na))
          r   (run-board {:config cfg :sync-result (int-array [0 8 0xFF 0xFF])}
                         (fn [_] @(driver/clone-sync! 1)))]
      (is (true? (:ok r)))))
  (testing "status 8 of an existing SID fails"
    (let [cfg (assoc-in (config :arm2sid) [:socket-one :dualsid] true)
          r   (run-board {:config cfg :sync-result (int-array [0 8 0xFF 0xFF])}
                         (fn [_] @(driver/clone-sync! 1)))]
      (is (false? (:ok r)))
      (is (= 8 (:status r)))))
  (testing "status 8 fails without a board config"
    (let [r (run-board {:sync-result (int-array [0 8 0xFF 0xFF])}
                       (fn [_] @(driver/clone-sync! 1)))]
      (is (false? (:ok r)))
      (is (= 8 (:status r)))))
  (testing "no SID synced"
    (let [r (run-board {:config      (config :armsid :enabled false)
                        :sync-result (int-array [8 8 0xFF 0xFF])}
                       (fn [_] @(driver/clone-sync! 1)))]
      (is (false? (:ok r)))
      (is (= 8 (:status r)))
      (is (re-find #"Nothing synced" (:message r)))))
  (testing "unwritten changes: the raw board reply decides"
    ;; A zero reply parses to disabled sockets
    (let [cfg (-> (config :armsid)
                  (assoc-in [:socket-one :dualsid] true)
                  (assoc :raw-config (byte-array 64)))
          r   (run-board {:config cfg :sync-result (int-array [0 8 0xFF 0xFF])}
                         (fn [_]
                           (swap! state/*state assoc :dirty true)
                           @(driver/clone-sync! 1)))]
      (is (true? (:ok r)))))
  (testing "unwritten changes without a raw config count every SID"
    (let [r (run-board {:config (config :armsid) :sync-result (int-array [0 8 0xFF 0xFF])}
                       (fn [_]
                         (swap! state/*state assoc :dirty true)
                         @(driver/clone-sync! 1)))]
      (is (false? (:ok r)))))
  (testing "no reply"
    (let [r (run-board {:sync-result nil} (fn [_] @(driver/clone-sync! 3)))]
      (is (false? (:ok r)))
      (is (nil? (:status r)))
      (is (= (driver/clone-status->text nil) (:message r)))))
  (testing "bad mask: status 1, no Java call"
    (let [calls (atom nil)
          r     (run-board {:sync-result (int-array [0 0 0 0])}
                           (fn [c] (reset! calls c) @(driver/clone-sync! 4)))]
      (is (= 1 (:status r)))
      (is (empty? @@calls))))
  (testing "clone bit clear: refused"
    (let [r (run-board {:cached 0x00} (fn [_] @(driver/clone-sync! 0)))]
      (is (= :no-clone-fw (:error r))))))

;;; Packets and io adapter

(deftest packets
  (testing "write packet, two writes"
    (let [p (driver/clone-write-packet [[0x1d 0x53 6] [0x1e 0xFF 0x1234]])]
      (is (= 64 (alength p)))
      (is (= [0x88 0x1d 0x53 0 6 0x1e 0xFF 0x12 0x34] (ub p)))
      (is (every? zero? (map #(aget p (int %)) (range 9 64))))))
  (testing "15 writes fill 61 bytes, 16 or none throw"
    (let [w (vec (repeat 15 [0x00 0x01 0]))]
      (is (= 61 (count (ub (driver/clone-write-packet w)))))
      (is (= 0xBC (first (ub (driver/clone-write-packet w)))))
      (is (thrown? clojure.lang.ExceptionInfo (driver/clone-write-packet (conj w [0 0 0]))))
      (is (thrown? clojure.lang.ExceptionInfo (driver/clone-write-packet [])))))
  (testing "value out of range throws"
    (is (thrown? clojure.lang.ExceptionInfo (driver/clone-write-packet [[0x100 0 0]])))
    (is (thrown? clojure.lang.ExceptionInfo (driver/clone-write-packet [[0 256 0]])))
    (is (thrown? clojure.lang.ExceptionInfo (driver/clone-write-packet [[0 0 0x10000]]))))
  (testing "delay packet"
    (is (= [0xC5 0x01 0x02] (ub (driver/clone-delay-packet 0x0102))))
    (is (= [0xC5 0xFF 0xFF] (ub (driver/clone-delay-packet 0xFFFF))))
    (is (thrown? clojure.lang.ExceptionInfo (driver/clone-delay-packet 0x10000)))))

(deftest io-batching
  (testing "one packet per batch, in order, flush sends nothing"
    (let [calls (atom nil)]
      (run-board {}
                 (fn [c]
                   (reset! calls c)
                   (let [io (driver/clone-io)]
                     ((:write-batch! io) [[0x1d 0x53 6] [0x1e 0x49 6]])
                     ((:flush! io))
                     ((:write-batch! io) [[0x1f 0x44 6]])
                     ((:flush! io))
                     ((:sleep-ms! io) 15)
                     ((:delay! io) 4))))
      (is (= [[:packet [0x88 0x1d 0x53 0 6 0x1e 0x49 0 6]]
              [:packet [0x84 0x1f 0x44 0 6]]
              [:sleep 15]
              [:packet [0xC5 0 4]]]
             @@calls))))
  (testing "a closed board throws instead of dropping the batch"
    (let [calls (atom nil)]
      (run-board {:connected false}
                 (fn [c]
                   (reset! calls c)
                   (is (thrown? clojure.lang.ExceptionInfo
                                ((:write-batch! (driver/clone-io)) [[0 0 0]])))
                   (is (thrown? clojure.lang.ExceptionInfo
                                ((:delay! (driver/clone-io)) 4)))))
      (is (empty? @@calls))))
  (testing "an oversized batch throws"
    (run-board {}
               (fn [_]
                 (is (thrown? clojure.lang.ExceptionInfo
                              ((:write-batch! (driver/clone-io)) (vec (repeat 16 [0 0 0])))))))))

(deftest io-reads
  (testing "value, with a delay packet first when the read has cycles"
    (let [calls (atom nil)
          v     (run-board {:reads [0x4E 0x4F]}
                           (fn [c]
                             (reset! calls c)
                             (let [io (driver/clone-io)]
                               [((:read! io) 0x1b 4) ((:read! io) 0x1c 0)])))]
      (is (= [0x4E 0x4F] v))
      (is (= [[:packet [0xC5 0 4]] [:read 0x1b] [:read 0x1c]] @@calls))))
  (testing "-1, nil and out of range are nil"
    (doseq [r [-1 nil 256]]
      (is (nil? (run-board {:reads [r]} (fn [_] ((:read! (driver/clone-io)) 0x1b 0)))) (str r))))
  (testing "a throw is nil"
    (is (nil? (run-board {} (fn [_]
                              (with-redefs [driver/jv-read (fn [_] (throw (ex-info "x" {})))]
                                ((:read! (driver/clone-io)) 0x1b 0)))))))
  (testing "a timeout is nil, later reads skip the board"
    (let [calls (atom nil)
          gate  (promise)]
      (run-board {}
                 (fn [c]
                   (reset! calls c)
                   (with-redefs [driver/read-timeout-ms 50
                                 driver/jv-read (fn [a] (swap! c conj [:read a]) @gate 7)]
                     (let [io (driver/clone-io)]
                       (is (nil? ((:read! io) 0x1b 0)))
                       (is (nil? ((:read! io) 0x1c 0)))
                       (deliver gate :go)))))
      (is (= [[:read 0x1b]] @@calls)))))

;;; run-clone-plan!

(defn- plan-run
  "Run `armsid-plan` on :armsid, socket 1 SID 1 with the stub board."
  ([m] (plan-run m :armsid))
  ([m chip]
   (let [calls (atom nil)
         m     (merge {:config (config :armsid) :caps armsid-caps} m)
         r     (run-board m (fn [c] (reset! calls c) @(driver/run-clone-plan! chip 1 1 armsid-plan)))]
     [r @@calls])))

(deftest plan-runs
  (let [[r calls] (plan-run {:reads [0x4E]})]
    (testing "result"
      (is (true? (:ok r)))
      (is (= [0x4E] (:reads r))))
    (testing "gate order, then the plan packets in order"
      (is (= [[:caps 1 1]
              [:ack]
              [:packet [0x8C 0x1d 0x53 0 6 0x1e 0x49 0 6 0x1f 0x44 0 6]]
              [:sleep 15]
              [:packet [0xC5 0 4]]
              [:read 0x1b]
              [:packet [0x84 0x1d 0 0 6]]]
             calls)))))

(deftest plan-base-from-config
  (testing "the SID address of the stored config is the default base"
    (let [cfg   (-> (config :armsid)
                    (assoc-in [:socket-two :chiptype] :armsid))
          calls (atom nil)]
      (run-board {:config cfg :caps armsid-caps :reads [0x4E]}
                 (fn [c]
                   (reset! calls c)
                   @(driver/run-clone-plan! :armsid 2 1 armsid-plan)))
      (is (= [0x8C 0x5d 0x53 0 6 0x5e 0x49 0 6 0x5f 0x44 0 6] (second (nth @@calls 2))))))
  (testing "an explicit base wins"
    (let [calls (atom nil)]
      (run-board {:config (config :armsid) :caps armsid-caps :reads [0x4E]}
                 (fn [c]
                   (reset! calls c)
                   @(driver/run-clone-plan! :armsid 1 1 armsid-plan {:base 0x20})))
      (is (= 0x3d (nth (second (nth @@calls 2)) 1))))))

(deftest plan-failures-run-exit
  (testing "a read timeout still sends the exit block"
    (let [[r calls] (plan-run {:reads [nil]})]
      (is (false? (:ok r)))
      (is (= :enter (:stage r)))
      (is (= [0x84 0x1d 0 0 6] (second (last calls)))))))

(deftest plan-gate-refusals
  (testing "each refusal reports a reason and touches no bus"
    (doseq [[label m chip reason]
            [["clone bit clear"      {:cached 0x01}                          :armsid :no-clone-fw]
             ["no caps reply"        {:caps nil}                             :armsid :no-caps]
             ["caps busy"            {:caps (caps 3 0x0C 1 3 2 0x39 7)}      :armsid :caps-status]
             ["caps error status"    {:caps (caps 3 0x0C 1 3 2 0x39 2)}      :armsid :caps-status]
             ["sid not ok"           {:caps (caps 3 0x0C 1 3 2 0x38 0)}      :armsid :not-sid-ok]
             ["other chip in caps"   {:caps (caps 2 0x0C 1 3 2 0x39 0)}      :armsid :chip-mismatch]
             ["chip arg vs config"   {}                                      :skpico :chip-mismatch]
             ["config unacknowledged" {:ack 1}                               :armsid :config-unacknowledged]
             ["no ack reply"         {:ack nil}                              :armsid :no-ack-reply]
             ["ack throws"           {:ack :throw}                           :armsid :no-ack-reply]
             ["real chip"            {:config (config :real)}                :real   :real]
             ["unknown chip"         {:config (config :unknown)}             :unknown :unknown]
             ["redipsid"             {:config (config :redipsid)}            :redipsid :redipsid]
             ["need confirmation"    {:config (config :armsid :need-confirmation true)} :armsid :need-confirmation]
             ["mirrored"             {:config (config :armsid :mirrored true)} :armsid :mirrored]
             ["socket disabled"      {:config (config :armsid :enabled false)} :armsid :socket-disabled]]
            :let [[r calls] (plan-run m chip)]]
      (is (false? (:ok r)) label)
      (is (= reason (:error r)) label)
      (is (= :gate (:stage r)) label)
      (is (seq (:message r)) label)
      (is (not (bus-traffic? calls)) label)))
  (testing "refusals decided by the stored config send nothing to the board"
    (doseq [m [{:config (config :real)} {:config (config :armsid :mirrored true)}]
            :let [[_ calls] (plan-run m (if (= :real (get-in m [:config :socket-one :chiptype])) :real :armsid))]]
      (is (empty? calls))))
  (testing "caps status is carried"
    (let [[r _] (plan-run {:caps (caps 3 0x0C 1 3 2 0x39 7)})]
      (is (= 7 (:status r)))
      (is (= (driver/clone-status->text 7) (:message r)))))
  (testing "malformed plan and bad socket"
    (let [calls (atom nil)]
      (run-board {:config (config :armsid) :caps armsid-caps}
                 (fn [c]
                   (reset! calls c)
                   (is (= :bad-plan (:error @(driver/run-clone-plan! :armsid 1 1 {:body [[:w 0x20 1 0]]}))))
                   (is (= :bad-args (:error @(driver/run-clone-plan! :armsid 3 1 armsid-plan))))))
      (is (empty? @@calls))))
  (testing "a running session refuses at once"
    (let [lock bus/bus-lock]
      (.lock lock)
      (try
        (let [[r calls] (plan-run {})]
          (is (= :busy (:error r)))
          (is (= :gate (:stage r)))
          (is (empty? calls)))
        (finally (.unlock lock))))))

(deftest plan-leaves-lock-free
  (plan-run {:reads [0x4E]})
  (is (false? (bus/busy?)))
  (plan-run {:ack 1})
  (is (false? (bus/busy?))))

;;; Driver 1.2.3: FMOpl mask, U64 flag, replies that time out

(deftest caps-parse-fmopl-mask-and-u64
  (let [m (driver/parse-clone-caps (Config$CloneCaps. 2 0x1C 3 1 2 0xFF 0 0x01))]
    (is (= 1 (:variants-fmopl m)))
    (is (contains? (:flags m) :skpico-u64))
    (is (= 0xFF (:flag-bits m))))
  (testing "the 7 argument constructor has an empty FMOpl mask and no U64 flag"
    (let [m (driver/parse-clone-caps armsid-caps)]
      (is (= 0 (:variants-fmopl m)))
      (is (not (contains? (:flags m) :skpico-u64))))))

(defn- version-reply
  "64 byte version reply of command byte `cmd` with version string `s`."
  [cmd ^String s]
  (let [b (byte-array 64)]
    (aset b 0 (unchecked-byte cmd))
    (aset b 1 (byte (count s)))
    (doseq [[i c] (map-indexed vector (.getBytes s "UTF-8"))]
      (aset b (+ 2 i) (byte c)))
    b))

(deftest version-reads
  (let [orig @state/*state]
    (try
      (testing "a reply of the command gives the string"
        (with-redefs [driver/read-raw (fn [c] (version-reply c "0.9.1"))]
          (is (= "0.9.1" (#'driver/do-read-fwversion)))
          (is (= "0.9.1" (#'driver/do-read-pcbversion)))))
      (testing "a reply of another command gives the error string"
        (with-redefs [driver/read-raw (fn [_] (version-reply 0x30 "0.9.1"))]
          (is (= "0.0.0-ERROR" (#'driver/do-read-fwversion)))
          (is (= "0.0-ERROR" (#'driver/do-read-pcbversion)))))
      (testing "no reply is nil and logged, without an exception"
        (swap! state/*state assoc :log [])
        (with-redefs [driver/read-raw (fn [_] nil)]
          (is (nil? (#'driver/do-read-fwversion)))
          (is (nil? (#'driver/do-read-pcbversion))))
        (let [log (pr-str (:log @state/*state))]
          (is (re-find #"Read FW version: no reply" log))
          (is (re-find #"Read PCB version: no reply" log))))
      (finally (reset! state/*state orig)))))

(deftest config-read-without-reply
  (let [orig @state/*state]
    (try
      (swap! state/*state assoc :log [] :config {:keep true})
      (let [reads (atom 0)]
        (with-redefs [driver/connected?      (fn [] true)
                      driver/do-read-config (fn [_] (swap! reads inc) nil)]
          @(driver/read-config!))
        (is (pos? @reads) "an open board gets a config read"))
      (is (= {:keep true} (:config @state/*state)))
      (is (re-find #"Read config: invalid response" (pr-str (:log @state/*state))))
      (is (not (re-find #"refused" (pr-str (:log @state/*state)))))
      (finally (reset! state/*state orig)))))

(deftest legacy-fpgasid-read-without-reply
  (let [orig @state/*state]
    (try
      (swap! state/*state assoc :log [])
      (with-redefs [driver/read-config-command (fn [& _] nil)]
        (is (= {:verified false} (fpgasid/read-fpgasid-configuration 0x20))))
      (is (re-find #"FPGASID configuration read: no reply" (pr-str (:log @state/*state))))
      (finally (reset! state/*state orig)))))
