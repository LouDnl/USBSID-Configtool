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
;; include the source code for the parts of those libraries used as well as
;; that of the covered work.

(ns usbsid.midi.transport
  "SysEx request/reply transport for the USBSID-Pico. One protocol, a
  javax.sound.midi implementation and a scripted fake for tests. Frames
  are vectors of ints 0-255. No function in this namespace throws to its caller."
  (:require
   [usbsid.midi.patch :as pt]
   [usbsid.midi.sysex :as sx])
  (:import
   [java.util.concurrent LinkedBlockingQueue TimeUnit]
   [javax.sound.midi MidiDevice MidiMessage MidiSystem MidiUnavailableException
    Receiver SysexMessage]))


;;; Protocol

(defprotocol SysexTransport
  (list-ports [t]
    "Return a vector of {:name :description :vendor :label} for each
    USBSID port with both an input and an output. Empty when none.")
  (open! [t port]
    "Open a port map from list-ports (nil picks the first). Return
    {:state s :port p :message m}. State is :open, :busy, :missing or
    :unavailable.")
  (close! [t]
    "Release the port. Return :closed.")
  (request! [t frame match-fn timeout-ms]
    "Send a frame and return the first reply for which match-fn is truthy
    as a vector of ints, or nil on timeout, closed port or any failure.
    One request is in flight, requests are paced.")
  (connected? [t]
    "True while a port is open."))

(def default-pace-ms
  "Minimum gap between requests. 32 back to back dumps lose replies."
  20)

(def default-timeout-ms 500)

(def port-pattern
  "Matches the USBSID port in name or description."
  #"(?i)usbsid")


;;; Reply matching

(defn reply-matcher
  "Return a match-fn for the header F0 50 <reply-cmd> <index>."
  [reply-cmd index]
  (fn [reply]
    (and (>= (count reply) 5)
         (= [0xF0 sx/manufacturer-id reply-cmd index] (subvec reply 0 4)))))

(defn ccmap-data-matcher
  "Return a match-fn for the CC map DATA reply of a page."
  [page]
  (reply-matcher sx/cmd-ccmap-data page))


;;; Reassembly

(def ^:private max-frame-size 4096)

(defn feed-chunk
  "Feed one SysEx message (vector of ints) to a reassembly buffer (nil or
  a vector). Return [buffer frame]: frame is a complete reply or nil. A
  message with status 0xF0 starts a frame, one with status 0xF7 continues
  it. A frame is complete when it ends with 0xF7. Other traffic is
  ignored."
  [buf chunk]
  (let [chunk (vec chunk)
        status (first chunk)
        done? (fn [b] (and (> (count b) 1) (= 0xF7 (peek b))))]
    (cond
      (empty? chunk) [buf nil]
      (= status 0xF0) (if (done? chunk) [nil chunk] [chunk nil])
      (and (= status 0xF7) (some? buf))
      (let [b (into buf (rest chunk))]
        (cond
          (done? b) [nil b]
          (> (count b) max-frame-size) [nil nil]
          :else [b nil]))
      :else [buf nil])))

(defn- ints->bytes ^bytes [frame]
  (byte-array (map unchecked-byte frame)))

(defn- bytes->ints [^bytes bs]
  (mapv #(bit-and (long %) 0xFF) bs))

(defn- message->ints
  "Return the bytes of a sysex message as ints, nil for other traffic."
  [^MidiMessage m]
  (when (instance? SysexMessage m)
    (bytes->ints (.getMessage m))))

(defn- make-collector
  "Return [receiver queue]. The receiver reassembles sysex replies and
  offers each complete frame to the queue."
  []
  (let [queue (LinkedBlockingQueue.)
        buf   (atom nil)]
    [(reify Receiver
       (send [_ m _ts]
         (when-let [chunk (message->ints m)]
           (let [[b frame] (feed-chunk @buf chunk)]
             (reset! buf b)
             (when frame (.offer queue frame)))))
       (close [_]))
     queue]))


;;; Pacing and exchange

(defn- make-pacer [pace-ms]
  {:pace-ms pace-ms :last-ns (atom nil)})

(defn- pace!
  "Sleep until pace-ms passed since the last request ended."
  [{:keys [pace-ms last-ns]}]
  (when-let [t @last-ns]
    (loop []
      (let [left (- (* pace-ms 1000000) (- (System/nanoTime) t))]
        (when (pos? left)
          (Thread/sleep (long (quot (+ left 999999) 1000000)))
          (recur))))))

(defn- pace-done! [{:keys [last-ns]}]
  (reset! last-ns (System/nanoTime)))

(defn- matches? [match-fn reply]
  (try (boolean (match-fn reply)) (catch Exception _ false)))

(defn- exchange!
  "Run one paced request. send-fn takes the frame and sends it. Replies
  that fail match-fn are dropped. Return the reply or nil."
  [lock pacer ^LinkedBlockingQueue queue send-fn frame match-fn timeout-ms]
  (locking lock
    (try
      (pace! pacer)
      (.clear queue)
      (let [deadline (+ (System/nanoTime) (* (long timeout-ms) 1000000))]
        (send-fn frame)
        (loop []
          (let [left (- deadline (System/nanoTime))]
            (when (pos? left)
              (let [reply (.poll queue left TimeUnit/NANOSECONDS)]
                (cond
                  (nil? reply) nil
                  (matches? match-fn reply) reply
                  :else (recur)))))))
      (catch InterruptedException _
        (.interrupt (Thread/currentThread))
        nil)
      (catch Exception _ nil)
      (finally (pace-done! pacer)))))


;;; Error mapping

(defn classify-error
  "Map a Throwable to a port-state keyword: :busy, :missing or
  :unavailable."
  [^Throwable t]
  (let [msg (str (.getMessage t))]
    (cond
      (instance? MidiUnavailableException t)
      (if (re-find #"(?i)no such|not found|no device|nonexist|disconnect" msg)
        :missing
        :busy)
      (instance? IllegalArgumentException t) :missing
      :else :unavailable)))

(defn- failure [state port ^Throwable t]
  {:state state :port port :message (or (.getMessage t) (str (class t)))})


;;; javax.sound.midi implementation

(defn system-devices
  "Return the MIDI devices of the JDK as maps of :name :description
  :vendor :device. Devices that fail to instantiate are skipped."
  []
  (into []
        (keep (fn [^javax.sound.midi.MidiDevice$Info i]
                (try
                  {:name        (.getName i)
                   :description (.getDescription i)
                   :vendor      (.getVendor i)
                   :device      (MidiSystem/getMidiDevice i)}
                  (catch Exception _ nil))))
        (MidiSystem/getMidiDeviceInfo)))

(defn- device-key [d] [(:name d) (:description d)])

(defn- can-receive? [d] (not (zero? (.getMaxReceivers ^MidiDevice (:device d)))))
(defn- can-transmit? [d] (not (zero? (.getMaxTransmitters ^MidiDevice (:device d)))))

(defn- matching-devices [devices pattern]
  (filter #(re-find pattern (str (:name %) " " (:description %))) devices))

(defn- ports-of [devices pattern]
  (let [ds (matching-devices devices pattern)
        outs (set (map device-key (filter can-receive? ds)))
        ins  (set (map device-key (filter can-transmit? ds)))]
    (into []
          (comp (map device-key)
                (distinct)
                (filter #(and (outs %) (ins %)))
                (map (fn [[n d]]
                       {:name n :description d
                        :vendor (:vendor (first (filter #(= [n d] (device-key %)) ds)))
                        :label (if (= n d) n (str n " - " d))})))
          ds)))

(defn- close-quietly [x]
  (try (when x (.close ^java.lang.AutoCloseable x)) (catch Throwable _ nil)))

(defn- release!
  "Close what an open session holds. Devices are closed only when the
  session opened them."
  [{:keys [transmitter receiver devices]}]
  (close-quietly transmitter)
  (close-quietly receiver)
  (doseq [{:keys [device owned?]} devices]
    (when owned? (close-quietly device))))

(defn- open-device
  "Open a MidiDevice unless already open. Return {:device d :owned? b}."
  [^MidiDevice d]
  (if (.isOpen d)
    {:device d :owned? false}
    (do (.open d) {:device d :owned? true})))

(defrecord JavaxTransport [devices-fn pattern pacer lock st]
  SysexTransport
  (list-ports [_]
    (try (ports-of (devices-fn) pattern)
         (catch Throwable _ [])))
  (open! [t port]
    (close! t)
    (let [session (atom {:devices []})
          port*   (volatile! port)]
      (try
        (let [devices (devices-fn)]
          (when (empty? devices)
            (throw (UnsupportedOperationException. "No MIDI devices")))
          (let [port (or port (first (ports-of devices pattern)))
                _    (vreset! port* port)
                key  (when port [(:name port) (:description port)])
                ds   (filter #(= key (device-key %)) devices)
                out  (first (filter can-receive? ds))
                in   (first (filter can-transmit? ds))]
            (if-not (and out in)
              {:state :missing :port port :message "USBSID MIDI port not found"}
              (let [out-s (open-device (:device out))
                    _     (swap! session update :devices conj out-s)
                    in-s  (open-device (:device in))
                    _     (swap! session update :devices conj in-s)
                    [receiver queue] (make-collector)
                    tx    (.getTransmitter ^MidiDevice (:device in))
                    _     (swap! session assoc :transmitter tx)
                    rx    (.getReceiver ^MidiDevice (:device out))]
                (.setReceiver tx receiver)
                (reset! st {:send-rx rx :queue queue
                            :session (assoc @session :receiver rx)
                            :devices [(:device out) (:device in)]})
                {:state :open :port port}))))
        (catch Throwable e
          (release! @session)
          (reset! st nil)
          (failure (if (instance? UnsupportedOperationException e)
                     :unavailable
                     (classify-error e))
                   @port* e)))))
  (close! [_]
    (when-let [s @st]
      (reset! st nil)
      (release! (:session s)))
    :closed)
  (request! [_ frame match-fn timeout-ms]
    (when-let [{:keys [send-rx queue]} @st]
      (exchange! lock pacer queue
                 (fn [f]
                   (.send ^Receiver send-rx
                          (SysexMessage. (ints->bytes f) (count f)) -1))
                 frame match-fn timeout-ms)))
  (connected? [_]
    (boolean (when-let [s @st]
               (every? #(.isOpen ^MidiDevice %) (:devices s))))))

(defn javax-transport
  "Build a javax.sound.midi transport. Options: :pace-ms (default 20),
  :pattern (regex over name and description, default USBSID) and
  :devices-fn (default system-devices, replaceable for tests)."
  ([] (javax-transport {}))
  ([{:keys [pace-ms pattern devices-fn]
     :or {pace-ms default-pace-ms pattern port-pattern devices-fn system-devices}}]
   (->JavaxTransport devices-fn pattern (make-pacer pace-ms) (Object.) (atom nil))))


;;; Fake implementation

(defn- script-replies
  "Return the message chunks the script gives for a frame. A script is a
  map (frame -> chunks) or a function (frame -> chunks). Chunks is a
  vector of message vectors, each fed as one SysEx message."
  [script frame]
  (when script (script frame)))

(defrecord FakeTransport [ports open-state script pacer lock st]
  SysexTransport
  (list-ports [_] (vec ports))
  (open! [_ port]
    (let [port (or port (first ports))
          state (if port open-state :missing)]
      (if (= :open state)
        (let [[receiver queue] (make-collector)]
          (reset! st {:receiver receiver :queue queue})
          {:state :open :port port})
        (do (reset! st nil)
            {:state state :port port :message (name state)}))))
  (close! [_] (reset! st nil) :closed)
  (request! [_ frame match-fn timeout-ms]
    (when-let [{:keys [receiver queue]} @st]
      (exchange! lock pacer queue
                 (fn [f]
                   (swap! (:sent pacer) conj {:frame (vec f) :ns (System/nanoTime)})
                   (doseq [chunk (script-replies script (vec f))]
                     (.send ^Receiver receiver
                            (SysexMessage. (ints->bytes chunk) (count chunk)) -1)))
                 frame match-fn timeout-ms)))
  (connected? [_] (some? @st)))

(defn fake-transport
  "Build a scripted fake. Options: :script (map or fn, frame -> vector of
  message chunks, nil for no reply), :ports (default one USBSID port),
  :open-state (default :open, or :busy/:missing/:unavailable to refuse)
  and :pace-ms (default 20). Chunks pass through the same reassembly
  as the JDK implementation."
  ([] (fake-transport {}))
  ([{:keys [script ports open-state pace-ms]
     :or {pace-ms default-pace-ms
          open-state :open
          ports [{:name "fake" :description "USBSID-Pico fake" :vendor "test"
                  :label "fake - USBSID-Pico fake"}]}}]
   (->FakeTransport ports open-state script
                    (assoc (make-pacer pace-ms) :sent (atom []))
                    (Object.) (atom nil))))

(defn sent
  "Return the frames a fake transport recorded as [{:frame f :ns t}]."
  [fake]
  @(:sent (:pacer fake)))


;;; CC map reads

(defn read-ccmap-page!
  "Request DUMP for a page. Return the parsed page
  {:page n :entries {id number-or-nil}} or nil."
  ([t page] (read-ccmap-page! t page default-timeout-ms))
  ([t page timeout-ms]
   (when-let [reply (request! t (sx/ccmap-dump-frame page)
                              (ccmap-data-matcher page) timeout-ms)]
     (sx/parse-ccmap-data reply))))

(defn read-ccmap!
  "Read pages 0-3 and return the 64 entry vector, or nil when a page
  fails."
  ([t] (read-ccmap! t default-timeout-ms))
  ([t timeout-ms]
   (let [pages (mapv #(read-ccmap-page! t % timeout-ms) (range sx/page-count))]
     (when (every? some? pages)
       (sx/assemble-ccmap pages)))))


;;; Patch reads

(defn patch-data-matcher
  "Return a match-fn for the DATA reply of a kind and slot."
  [kind index]
  (reply-matcher (:data (pt/kinds kind)) index))

(defn read-patch!
  "Request DUMP for a slot of a kind (:sid :fmopl :arp). Return the parsed
  {:index n :data d} or nil."
  ([t kind index] (read-patch! t kind index default-timeout-ms))
  ([t kind index timeout-ms]
   (when-let [reply (request! t (pt/patch-dump-frame kind index)
                              (patch-data-matcher kind index) timeout-ms)]
     (pt/parse-patch-data kind reply))))
