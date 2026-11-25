;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; transport.clj (Configtool)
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

(ns usbsid.midi.transport-test
  "Tests for the SysEx transport on the fake and on stub MIDI devices"
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.midi.sysex :as sx]
   [usbsid.midi.transport :as tr])
  (:import
   [javax.sound.midi MidiDevice MidiUnavailableException Receiver ShortMessage
    SysexMessage Transmitter]))

(def entries-0 (vec (range 0 24)))

(defn- data-for
  "Reply for a DUMP request frame: the matching DATA frame."
  [frame]
  (let [page (nth frame 3)]
    (sx/ccmap-data-frame page (mapv #(+ % (* page 24)) (range 24)))))

(defn- script [frame] [(data-for frame)])

(defn- opened [t]
  (let [r (tr/open! t nil)]
    (is (= :open (:state r)))
    t))

(deftest request-reply-match
  (let [t (opened (tr/fake-transport {:script script :pace-ms 1}))
        r (tr/request! t (sx/ccmap-dump-frame 2) (tr/ccmap-data-matcher 2) 500)]
    (is (= 53 (count r)))
    (is (= [0xF0 0x50 0x2E 2] (subvec r 0 4)))
    (is (= [(sx/ccmap-dump-frame 2)] (mapv :frame (tr/sent t))))))

(deftest match-by-cmd-and-index
  (testing "a reply for another page is dropped, the right one returned"
    (let [t (opened (tr/fake-transport
                     {:script (fn [f] [(sx/ccmap-data-frame 0 (vec (repeat 24 nil)))
                                       (data-for f)])
                      :pace-ms 1}))
          r (tr/request! t (sx/ccmap-dump-frame 3) (tr/ccmap-data-matcher 3) 500)]
      (is (= 3 (nth r 3)))))
  (testing "a reply with the wrong cmd never matches"
    (let [t (opened (tr/fake-transport
                     {:script (fn [_] [[0xF0 0x50 0x22 0x00 0xF7]]) :pace-ms 1}))]
      (is (nil? (tr/request! t (sx/ccmap-dump-frame 0) (tr/ccmap-data-matcher 0) 80))))))

(deftest timeout
  (let [t (opened (tr/fake-transport {:script (constantly nil) :pace-ms 1}))
        t0 (System/nanoTime)
        r (tr/request! t (sx/ccmap-dump-frame 0) (tr/ccmap-data-matcher 0) 100)
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (is (nil? r))
    (is (<= 100 ms 600))))

(deftest split-continuation-chunks
  (let [full (data-for (sx/ccmap-dump-frame 1))
        chunks [(subvec full 0 10)
                (into [0xF7] (subvec full 10 30))
                (into [0xF7] (subvec full 30))]
        t (opened (tr/fake-transport {:script (constantly chunks) :pace-ms 1}))
        r (tr/request! t (sx/ccmap-dump-frame 1) (tr/ccmap-data-matcher 1) 500)]
    (is (= full r))
    (is (= 24 (count (:entries (sx/parse-ccmap-data r)))))))

(deftest feed-chunk-rules
  (is (= [nil [0xF0 1 0xF7]] (tr/feed-chunk nil [0xF0 1 0xF7])))
  (is (= [[0xF0 1] nil] (tr/feed-chunk nil [0xF0 1])))
  (is (= [nil [0xF0 1 2 0xF7]] (tr/feed-chunk [0xF0 1] [0xF7 2 0xF7])))
  (testing "continuation without a start is ignored"
    (is (= [nil nil] (tr/feed-chunk nil [0xF7 2 0xF7]))))
  (testing "a new start drops the unfinished frame"
    (is (= [[0xF0 9] nil] (tr/feed-chunk [0xF0 1] [0xF0 9]))))
  (testing "other status bytes are ignored"
    (is (= [[0xF0 1] nil] (tr/feed-chunk [0xF0 1] [0xF8])))))

(deftest pacing
  (let [pace 60
        t (opened (tr/fake-transport {:script script :pace-ms pace}))]
    (dotimes [i 4]
      (is (some? (tr/request! t (sx/ccmap-dump-frame (mod i 4))
                              (tr/ccmap-data-matcher (mod i 4)) 500))))
    (let [ns (map :ns (tr/sent t))
          gaps (map (fn [a b] (/ (- b a) 1e6)) ns (rest ns))]
      (is (= 3 (count gaps)))
      (is (every? #(>= % (- pace 1)) gaps) (pr-str gaps)))))

(deftest read-ccmap-assembles-64
  (let [t (opened (tr/fake-transport {:script script :pace-ms 1}))
        m (tr/read-ccmap! t 500)]
    (is (= 64 (count m)))
    (is (= (vec (range 64)) m))))

(deftest closed-and-refused-never-throw
  (let [t (tr/fake-transport {:script script :pace-ms 1})]
    (is (false? (boolean (tr/connected? t))))
    (is (nil? (tr/request! t (sx/ccmap-dump-frame 0) (constantly true) 50)))
    (is (nil? (tr/request! (opened t) [0xF0] (fn [_] (throw (Exception. "x"))) 50))))
  (is (= :busy (:state (tr/open! (tr/fake-transport {:open-state :busy}) nil))))
  (is (= :missing (:state (tr/open! (tr/fake-transport {:ports []}) nil)))))


;;; Stub MIDI devices

(defn- stub-device
  "Build a MidiDevice stub. :rx and :tx are max receivers/transmitters,
  :on-open runs on open, :on-send gets each message sent to its receiver,
  :tx-box is an atom receiving the Receiver set on the transmitter."
  [{:keys [rx tx on-open on-send tx-box open?] :or {rx 0 tx 0}}]
  (let [state (atom (boolean open?))]
    (reify MidiDevice
      (open [_] (when on-open (on-open)) (reset! state true))
      (close [_] (reset! state false))
      (isOpen [_] @state)
      (getMaxReceivers [_] rx)
      (getMaxTransmitters [_] tx)
      (getReceiver [_]
        (reify Receiver
          (send [_ m ts] (when on-send (on-send m)))
          (close [_])))
      (getTransmitter [_]
        (reify Transmitter
          (setReceiver [_ r] (reset! tx-box r))
          (getReceiver [_] @tx-box)
          (close [_]))))))

(defn- stub-board
  "Return a devices-fn for a board named v15 whose description holds
  USBSID. Replies to sysex requests through the script."
  [script & {:keys [out-open-error]}]
  (let [tx-box (atom nil)
        reply! (fn [msg]
                 (let [b (vec (map #(bit-and (long %) 0xFF) (.getMessage ^SysexMessage msg)))]
                   (when-let [r @tx-box]
                     (.send ^Receiver r (ShortMessage. 0xF8) -1)
                     (.send ^Receiver r (ShortMessage. 0xFE) -1)
                     (doseq [c (script b)]
                       (.send ^Receiver r (SysexMessage. (byte-array (map unchecked-byte c)) (count c)) -1)))))
        out (stub-device {:rx -1 :on-send reply! :on-open out-open-error})
        in  (stub-device {:tx -1 :tx-box tx-box})
        other (stub-device {:rx -1})]
    (fn []
      [{:name "Gervill" :description "Software MIDI Synthesizer" :vendor "x" :device other}
       {:name "v15 [hw:1,0,0]" :description "USBSID-Pico2 v1.5, USB MIDI" :vendor "ALSA" :device out}
       {:name "v15 [hw:1,0,0]" :description "USBSID-Pico2 v1.5, USB MIDI" :vendor "ALSA" :device in}
       {:name "Mini [hw:3,0,0]" :description "Launchpad Mini" :vendor "ALSA" :device (stub-device {:rx -1})}
       {:name "Mini [hw:3,0,0]" :description "Launchpad Mini" :vendor "ALSA" :device (stub-device {:tx -1})}])))

(deftest javax-port-list-matches-description
  (let [t (tr/javax-transport {:devices-fn (stub-board script)})
        ports (tr/list-ports t)]
    (is (= ["v15 [hw:1,0,0]"] (map :name ports)))
    (is (re-find #"USBSID" (:label (first ports))))))

(deftest javax-roundtrip-with-stray-traffic-and-split
  (let [full (data-for (sx/ccmap-dump-frame 0))
        t (tr/javax-transport
           {:pace-ms 1
            :devices-fn (stub-board (fn [_] [[0xF0 0x2D 0x01 0xF7]
                                             (subvec full 0 12)
                                             (into [0xF7] (subvec full 12))]))})]
    (is (= :open (:state (tr/open! t nil))))
    (is (tr/connected? t))
    (is (= full (tr/request! t (sx/ccmap-dump-frame 0) (tr/ccmap-data-matcher 0) 500)))
    (is (= :closed (tr/close! t)))
    (is (not (tr/connected? t)))
    (is (nil? (tr/request! t (sx/ccmap-dump-frame 0) (constantly true) 50)))))

(deftest javax-error-mapping
  (testing "busy"
    (let [t (tr/javax-transport
             {:devices-fn (stub-board script
                                      :out-open-error
                                      #(throw (MidiUnavailableException. "Device or resource busy")))})
          r (tr/open! t nil)]
      (is (= :busy (:state r)))
      (is (not (tr/connected? t)))))
  (testing "missing port"
    (let [t (tr/javax-transport {:devices-fn (stub-board script) :pattern #"(?i)nomatch"})]
      (is (= :missing (:state (tr/open! t nil))))))
  (testing "missing after unplug"
    (let [t (tr/javax-transport {:devices-fn (stub-board script)})]
      (is (= :missing (:state (tr/open! t {:name "gone" :description "USBSID gone"}))))))
  (testing "no MIDI support"
    (is (= :unavailable
           (:state (tr/open! (tr/javax-transport
                              {:devices-fn #(throw (NoClassDefFoundError. "javax/sound/midi"))})
                             nil))))
    (is (= :unavailable
           (:state (tr/open! (tr/javax-transport {:devices-fn (constantly [])}) nil))))
    (is (= [] (tr/list-ports (tr/javax-transport
                              {:devices-fn #(throw (NoClassDefFoundError. "x"))}))))))

(deftest classify-error-keywords
  (is (= :busy (tr/classify-error (MidiUnavailableException. "Device or resource busy"))))
  (is (= :missing (tr/classify-error (MidiUnavailableException. "No such device"))))
  (is (= :missing (tr/classify-error (IllegalArgumentException. "unknown"))))
  (is (= :unavailable (tr/classify-error (NoClassDefFoundError. "x")))))
