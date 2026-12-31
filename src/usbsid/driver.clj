;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; driver.clj (Configtool)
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

(ns usbsid.driver
  "Will drive you to the chiptune garden!"
  (:require
   [clojure.java.io :as io]
   [clojure.string :as string]
   [usbsid.boards :as boards]
   [usbsid.logging :as logging]
   [usbsid.state :as state]
   [usbsid.net :as net]
   [usbsid.sid.bus :as bus]
   [usbsid.sid.tone :as tone]
   [usbsid.config-model :as model])
  (:import
   [java.util.concurrent.locks ReentrantLock]
   [org.usb4java LibUsb]
   [usbsid USBSID USBSIDDevice USBSIDDevice$DeviceInfo
    Config$Cfg Config$CLK Cmd]))


;;; Only just this once, I promise!

(defonce ^:private drv-atom (atom nil))


;;; Byte helpers

(defn b->int [b] (Byte/toUnsignedInt b))

(defn ba-get [^bytes arr i] (b->int (aget arr i)))

(defn cfg-byte [v] (unchecked-byte (bit-and v 0xff)))

(defn- sid-addr [id]
  (case (int id) 0 0x00, 1 0x20, 2 0x40, 3 0x60, 0xFF))


;;; Parsers

(defmulti parse-config-bytes*
  "Parse the 64-byte config response into a config map. Dispatches on the
   firmware-line keyword (`:v0_7` / `:legacy`). See PROJECT.md §9.0.2."
  (fn [fw-line _buf] fw-line))

(defmethod parse-config-bytes* :v0_7
  [_ ^bytes buf]
  (let [g         (fn [i] (ba-get buf i)) ; get byte from buffer
        clock-val (bit-or (bit-shift-left (g 7) 16)
                          (bit-shift-left (g 8) 8)
                          (g 9))
        clk-enum  (Config$CLK/getCLK (int clock-val))
        clk-id    (if clk-enum (Config$CLK/clkID clk-enum) 1)
        s1-id1    (bit-and (g 13) 0xF)
        s1-id2    (bit-shift-right (bit-and (g 13) 0xF0) 4)
        s2-id1    (bit-and (g 24) 0xF)
        s2-id2    (bit-shift-right (bit-and (g 24) 0xF0) 4)]
    {; future use
     :raw-config           buf
     ; states
     :need-confirmation    (pos? (g 2)) ; Need configuration confirmation v1.5+ only
     :socket_change_detect (pos? (g 3)) ; Disable socket change detection v1.5+ only
     :preset_auto_detect   (pos? (bit-and (g 4) 0x80))
     :last-preset          (:key (get model/preset-by-id (bit-and (g 4) 0x7f)))
     ; Clockworx
     :lock-clockrate       (pos? (g 5))
     :external-clock       (pos? (bit-and (g 6) 0x1)) ; bit 0 = external_clock, set by firmware clock detection, read-only
     :clock-link           (pos? (bit-and (g 6) 0x2)) ; bit 1 = board_clock_link, set with LINK_CLOCK (0x84)
     :midi-uart            {:supported (pos? (g 50))                 ; byte 50, 0 = unsupported (RP2040 or old firmware)
                            :enabled   (pos? (bit-and (g 50) 0x80))  ; bit 7 = MIDI UART in enabled
                            :gpio      (bit-and (g 50) 0x7f)}        ; bits 0-6 = GPIO, set with SET_MIDI_UART (0x63)
     :rx-ring              (pos? (g 59))             ; byte 59, USB RX ringbuffer, applies after save + reboot
     :inband               (pos? (g 48))             ; byte 48, in-band config mode over SID registers
     :clock-rate           (:key (get model/clock-rate-by-id clk-id {:key :pal}))
     ; SocketOne
     :socket-one           {:enabled  (pos? (g 10))
                            :dualsid  (pos? (g 11))
                            :chiptype (:key (get model/chip-type-by-id (g 12) {:key :unknown}))
                            :sid1     {:id   s1-id1
                                       :addr (sid-addr s1-id1)
                                       :type (:key (get model/sid-type-by-id (g 14) {:key :unknown}))}
                            :sid2     {:id   s1-id2
                                       :addr (sid-addr s1-id2)
                                       :type (:key (get model/sid-type-by-id (g 15) {:key :unknown}))}}
     ; SocketTwo
     :socket-two           {:enabled  (pos? (g 20))
                            :dualsid  (pos? (g 21))
                            :chiptype (:key (get model/chip-type-by-id (g 23) {:key :unknown}))
                            :sid1     {:id   s2-id1
                                       :addr (sid-addr s2-id1)
                                       :type (:key (get model/sid-type-by-id (g 25) {:key :unknown}))}
                            :sid2     {:id   s2-id2
                                       :addr (sid-addr s2-id2)
                                       :type (:key (get model/sid-type-by-id (g 26) {:key :unknown}))}}
     ; Bright light, bright light!!
     :led                  {:enabled      (pos? (g 30))
                            :idle-breathe (pos? (g 31))}
     ; I can see colors!
     :rgbled               {:enabled      (pos? (g 40))
                            :idle-breathe (pos? (g 41))
                            :brightness   (g 42)
                            :sid-to-use   (let [v (g 43)] (if (or (zero? v) (= v 0xFF)) -1 v))}
     ; Stuffs
     :cdc                  {:enabled (pos? (g 51))}
     :webusb               {:enabled (pos? (g 52))}
     :asid                 {:enabled (pos? (g 53))}
     :midi                 {:enabled      (pos? (g 54))
                            :emulator-app (g 49)} ; C64 MIDI app, 0 Cynthcart, 1 SID SYNTH
     ; Stuff for keyboard people
     :fmopl                {:enabled (pos? (g 55))
                            :sidno   (g 56)}
     ; Headphonez on!
     :stereo-en            (pos? (g 57))
     :lock-audio-sw        (pos? (g 58))
     :mirrored             (pos? (bit-and (g 60) 0x1))
     :flipped              (pos? (bit-and (g 60) 0x2))
     :mixed                (pos? (bit-and (g 60) 0x4))}))

(defmethod parse-config-bytes* :legacy
  [_ ^bytes buf]
  ; v0.5.0 / v0.6.0 / v0.6.4 firmware byte layout. Differences vs v0.7.x:
  ; - byte 2, 3, 60 are unused (need-confirmation / socket_change_detect / mirror-flip-mix don't exist).
  ; - byte 4 is unused (preset_auto_detect and last_preset don't exist)
  ; - bytes 13 + 24 store clonetype (NOT packed SID-id nibbles). SID ids are implicit (0..3).
  ; - byte 22 stores the (global) mirrored flag.
  ; - chiptype byte 12/23 is the 3-value legacy enum (real/clone/unknown); combine with clonetype
  ;   byte to map onto the unified flat chip-types model via model/legacy->flat-chip.
  (let [g         (fn [i] (ba-get buf i))
        clock-val (bit-or (bit-shift-left (g 7) 16)
                          (bit-shift-left (g 8) 8)
                          (g 9))
        clk-enum  (Config$CLK/getCLK (int clock-val))
        clk-id    (if clk-enum (Config$CLK/clkID clk-enum) 1)]
    {:raw-config           buf
     :need-confirmation    false
     :socket_change_detect false
     :lock-clockrate       (pos? (g 5))
     :external-clock       (pos? (g 6))
     :clock-rate           (:key (get model/clock-rate-by-id clk-id {:key :pal}))
     :socket-one           {:enabled  (pos? (g 10))
                            :dualsid  (pos? (g 11))
                            :chiptype (model/legacy->flat-chip (g 12) (g 13))
                            :sid1     {:id   0
                                       :addr (sid-addr 0)
                                       :type (:key (get model/sid-type-by-id (g 14) {:key :unknown}))}
                            :sid2     {:id   1
                                       :addr (sid-addr 1)
                                       :type (:key (get model/sid-type-by-id (g 15) {:key :unknown}))}}
     :socket-two           {:enabled  (pos? (g 20))
                            :dualsid  (pos? (g 21))
                            :chiptype (model/legacy->flat-chip (g 23) (g 24))
                            :sid1     {:id   2
                                       :addr (sid-addr 2)
                                       :type (:key (get model/sid-type-by-id (g 25) {:key :unknown}))}
                            :sid2     {:id   3
                                       :addr (sid-addr 3)
                                       :type (:key (get model/sid-type-by-id (g 26) {:key :unknown}))}}
     :led                  {:enabled      (pos? (g 30))
                            :idle-breathe (pos? (g 31))}
     :rgbled               {:enabled      (pos? (g 40))
                            :idle-breathe (pos? (g 41))
                            :brightness   (g 42)
                            :sid-to-use   (let [v (g 43)] (if (or (zero? v) (= v 0xFF)) -1 v))}
     :cdc                  {:enabled (pos? (g 51))}
     :webusb               {:enabled (pos? (g 52))}
     :asid                 {:enabled (pos? (g 53))}
     :midi                 {:enabled (pos? (g 54))}
     :fmopl                {:enabled (pos? (g 55))
                            :sidno   (g 56)}
     :stereo-en            (pos? (g 57))
     :lock-audio-sw        (pos? (g 58))
     :mirrored             (pos? (g 22))
     :flipped              false
     :mixed                false}))

(defn parse-config-bytes
  "Parse the 64-byte config response. Single-arg form (legacy callsites + tests)
   assumes the current `:v0_7` byte layout. Pass `fw-line` to dispatch on a
   different firmware schema (`:legacy` for v0.5.x / v0.6.x)."
  ([buf]         (parse-config-bytes* :v0_7 buf))
  ([fw-line buf] (parse-config-bytes* fw-line buf)))


;;; Write config helpers

(def config-path->command-id ; gets config->commands location id in list (fw v0.7.0+ only!)
  {[:clock-rate]             0
   [:lock-clockrate]         0
   [:socket-one :enabled]    1
   [:socket-one :dualsid]    2
   [:socket-one :chiptype]   3
   [:socket-one :sid1 :type] 4
   [:socket-one :sid2 :type] 5
   [:socket-two :enabled]    6
   [:socket-two :dualsid]    7
   [:socket-two :chiptype]   8
   [:socket-two :sid1 :type] 9
   [:socket-two :sid2 :type] 10
   [:led :enabled]           11
   [:led :idle-breathe]      12
   [:rgbled :enabled]        13
   [:rgbled :idle-breathe]   14
   [:rgbled :brightness]     15
   [:rgbled :sid-to-use]     16
   [:asid :enabled]          17
   [:midi :enabled]          18
   [:fmopl :enabled]         19
   [:fmopl :sidno]           19
   [:stereo-en]              20
   [:lock-audio-sw]          21
   [:mirrored]               22
   [:flipped]                23
   [:mixed]                  24
   [:socket_change_detect]   25
   [:preset_auto_detect]     26
   [:rx-ring]                27
   [:midi :emulator-app]     28
   [:inband]                 29})

(defmulti config->commands*
  "Convert a config map to a seq of [section item value] triples for SET_CONFIG.
   Dispatch on firmware-line keyword (`:v0_7` / `:legacy`). See PROJECT.md §9.0.2."
  (fn [fw-line _cfg] fw-line))

(defmethod config->commands* :v0_7
  [_ {:keys [singles] :as cfg}]
  (let [cfg (if singles
              (model/deep-merge model/initial-config cfg)
              cfg)
        s1  (:socket-one cfg)
        s2  (:socket-two cfg)
        led (:led cfg)
        rgb (:rgbled cfg)]
    [[0x0 (:id (get model/clock-rate-by-key (:clock-rate cfg) {:id 1}))
      (if (:lock-clockrate cfg) 1 0)] ; 0
     [0x1 0x0 (if (:enabled s1) 1 0)] ; 1
     [0x1 0x1 (if (:dualsid s1) 1 0)] ; 2
     [0x1 0x2 (:id (get model/chip-type-by-key (:chiptype s1) {:id 1}))] ; 3
     [0x1 0x4 (:id (get model/sid-type-by-key (get-in s1 [:sid1 :type]) {:id 0}))] ; 4
     [0x1 0x5 (:id (get model/sid-type-by-key (get-in s1 [:sid2 :type]) {:id 0}))] ; 5
     [0x2 0x0 (if (:enabled s2) 1 0)] ; 6
     [0x2 0x1 (if (:dualsid s2) 1 0)] ; 7
     [0x2 0x2 (:id (get model/chip-type-by-key (:chiptype s2) {:id 1}))] ; 8
     [0x2 0x4 (:id (get model/sid-type-by-key (get-in s2 [:sid1 :type]) {:id 0}))] ; 9
     [0x2 0x5 (:id (get model/sid-type-by-key (get-in s2 [:sid2 :type]) {:id 0}))] ; 10
     [0x3 0x0 (if (:enabled led) 1 0)] ; 11
     [0x3 0x1 (if (:idle-breathe led) 1 0)] ; 12
     [0x4 0x0 (if (:enabled rgb) 1 0)] ; 13
     [0x4 0x1 (if (:idle-breathe rgb) 1 0)] ; 14
     [0x4 0x2 (:brightness rgb)] ; 15
     [0x4 0x3 (max 0 (:sid-to-use rgb))] ; 16
     [0x7 (if (get-in cfg [:asid :enabled]) 1 0) 0] ; 17
     [0x8 (if (get-in cfg [:midi :enabled]) 1 0) 0] ; 18
     ; BOARD_FMOPL: buffer[2] = enabled, buffer[3] = SID number 1~4. The firmware
     ; assigns FMOpl by SID number, enabled with SID number 0 clears that assignment.
     [0x9 (if (get-in cfg [:fmopl :enabled]) 1 0)
      (if (get-in cfg [:fmopl :enabled]) (max 0 (min 4 (or (get-in cfg [:fmopl :sidno]) 0))) 0)] ; 19
     [0xA (if (:stereo-en cfg) 1 0) 0] ; 20
     [0xB (if (:lock-audio-sw cfg) 1 0) 0] ; 21
     [0xC (if (:mirrored cfg) 1 0) 0] ; 22
     [0xD (if (:flipped cfg) 1 0) 0] ; 23
     [0xE (if (:mixed cfg) 1 0) 0] ; 24
     [0xF (if (:socket_change_detect cfg) 1 0) 0] ; 25
     [0x10 (if (:preset_auto_detect cfg) 1 0) 0] ; 26
     [0x11 (if (:rx-ring cfg) 1 0) 0] ; 27 (BOARD_RXRING item 17)
     ; BOARD_EMUAPP item 19, RAM only, applies at emulator start
     [0x13 (max 0 (min 1 (or (get-in cfg [:midi :emulator-app]) 0))) 0] ; 28
     [0x14 (if (:inband cfg) 1 0) 0]])) ; 29 (BOARD_INBAND item 20)

(defn- legacy-socket-cmds
  "SET_CONFIG triples for one legacy-firmware socket.
   `section` = 0x1 (s1) or 0x2 (s2). Drops chip writes whose flat key has
   no legacy {chiptype, clonetype} mapping (`:arm2sid`, `:pdsid`, `:backsid`,
   `:sidemu`) - those would silently no-op on firmware. Caller logs this
   drop via the writer-level guard in `send-config!`."
  [section sock]
  (let [chip-key (:chiptype sock)
        legacy   (model/flat-chip->legacy chip-key)]
    (cond-> [[section 0x0 (if (:enabled sock) 1 0)]
             [section 0x1 (if (:dualsid sock) 1 0)]]
      legacy (conj [section 0x2 (:chiptype legacy)]
                   [section 0x3 (:clonetype legacy)])
      true   (conj [section 0x4 (:id (get model/sid-type-by-key (get-in sock [:sid1 :type]) {:id 0}))]
                   [section 0x5 (:id (get model/sid-type-by-key (get-in sock [:sid2 :type]) {:id 0}))]))))

(defmethod config->commands* :legacy
  [_ cfg]
  ; v0.5.0 / v0.6.0 / v0.6.4 SET_CONFIG grid (config.c:467-633). Differences vs v0.7:
  ; - chip class needs the split `chiptype` (0x_/0x2) + `clonetype` (0x_/0x3) writes.
  ; - global `mirrored` goes through `[0x2 0x6 v]`, NOT `[0xC v 0]`.
  ; - sections 0xD (flipped) and 0xE (mixed) don't exist; omit the writes.
  (let [s1  (:socket-one cfg)
        s2  (:socket-two cfg)
        led (:led cfg)
        rgb (:rgbled cfg)]
    (concat
     [[0x0 (:id (get model/clock-rate-by-key (:clock-rate cfg) {:id 1}))
       (if (:lock-clockrate cfg) 1 0)]]
     (legacy-socket-cmds 0x1 s1)
     (legacy-socket-cmds 0x2 s2)
     [[0x2 0x6 (if (:mirrored cfg) 1 0)]
      [0x3 0x0 (if (:enabled led) 1 0)]
      [0x3 0x1 (if (:idle-breathe led) 1 0)]
      [0x4 0x0 (if (:enabled rgb) 1 0)]
      [0x4 0x1 (if (:idle-breathe rgb) 1 0)]
      [0x4 0x2 (:brightness rgb)]
      [0x4 0x3 (max 0 (:sid-to-use rgb))]
      [0x9 (if (get-in cfg [:fmopl :enabled]) 1 0) 0]
      [0xA (if (:stereo-en cfg) 1 0) 0]
      [0xB (if (:lock-audio-sw cfg) 1 0) 0]])))

(defn config->commands
  "Single-arg form (legacy callsites + tests) targets the current `:v0_7`
   firmware. Pass `fw-line` to target the legacy schema (`:legacy`)."
  ([cfg]         (config->commands* :v0_7 cfg))
  ([fw-line cfg] (config->commands* fw-line cfg)))

(defn filter-supported-commands
  "Drop SET_CONFIG triples the firmware does not know. Item 0x11 (BOARD_RXRING)
   needs firmware newer than 0.8.1. Item 0x13 (BOARD_EMUAPP) needs firmware
   newer than the last release and its emulator feature bit. Item 0x14
   (BOARD_INBAND) needs firmware 0.9.1 or newer. The two-arity form has no
   features byte and drops item 0x13."
  ([fw-version cmds]
   (filter-supported-commands fw-version nil cmds))
  ([fw-version features cmds]
   (let [rx-ok?     (model/rx-ring-version? fw-version)
         inband-ok? (model/inband-version? fw-version)
         app-ok?    (model/supports? {:fw-version fw-version :features features}
                                     :c64-app)]
     (vec (remove (fn [[a]]
                    (or (and (= a 0x11) (not rx-ok?))
                        (and (= a 0x13) (not app-ok?))
                        (and (= a 0x14) (not inband-ok?))))
                  cmds)))))

(defn- set-cfg
  "Wrapper around .USBSID_sendconfigcommand"
  [& {:keys [a b c d]
      :or {a 0 b 0 c 0 d 0}}]
  (.USBSID_sendconfigcommand
   @drv-atom
   (bit-and (.get Config$Cfg/SET_CONFIG) 0xff)
   (into-array Byte [(cfg-byte a) (cfg-byte b) (cfg-byte c) (cfg-byte d)])))

(defn- current-fw-line
  "Read the firmware-line keyword from connection state. Defaults to `:v0_7`
   when no board is connected (preview / dry-run from tests stays on the
   newest schema)."
  []
  (get-in @state/*state [:connection :fw-line] :v0_7))

(declare connected? refuse-offline)

(defn send-config!
  "Write all settings from the supplied config, 1 write per setting.
   Dispatch on the connected board's firmware-line keyword. Without an
   open board log a refusal and return false."
  [cfg]
  (if-not (connected?)
    (refuse-offline "Send config" false)
    (let [fw-line (current-fw-line)]
      (when (= fw-line :legacy)
        (doseq [sk [:socket-one :socket-two]
                :let [chip (get-in cfg [sk :chiptype])]
                :when (and chip (not (model/legacy-supports-chip? chip)))]
          (state/log! (format "send-config! skipping %s chiptype %s - no v0.5/0.6 equivalent"
                              (name sk) (name chip)))))
      (doall
       (doseq [[a b c] (filter-supported-commands
                        (get-in @state/*state [:connection :fw-version])
                        (get-in @state/*state [:connection :features])
                        (config->commands fw-line cfg))]
         (try
           (set-cfg {:a a :b b :c c})
           (catch Exception e
             (state/log! (format "send-config! error [0x%X 0x%X 0x%X]: %s" a b c (.getMessage e)))
             (throw e))))))))


;;; Internal driver API

(defn- with-driver
  "Throwable catch wrapper around driver functions.
   Catches Error (e.g. UnsatisfiedLinkError on macOS hardened-runtime dylib load fails)
   so the future doesn't die silently."
  [label f]
  (future
    (try
      (f)
      (catch Throwable t
        (logging/severe (str label " error") t)
        (state/log! (str label " error: " (.getName (class t)) " - " (.getMessage t)))))))

(defn- valid-fw-version?
  "FW version looks like '0.6.0-BETA.20250101', starts with 'digit', length > 3."
  [s]
  (and (string? s) (> (count s) 3) (string/includes? s ".") (not (string/includes? s "ERROR"))))

(defn- valid-pcb-version?
  "PCB version looks like '1.5', has a dot, length > 2."
  [s]
  (and (string? s) (> (count s) 2) (string/includes? s ".") (not (string/includes? s "ERROR"))))

(defn- read-with-retry
  "Reads can sometimes return garbage.
   Call read-fn up to max-attempts times, sleeping delay-ms between each,
   until valid-fn returns true. Returns last result regardless."
  [read-fn valid-fn max-attempts delay-ms]
  (loop [n max-attempts]
    (let [result (try (read-fn)
                      (catch Exception e
                        (state/log! (str "Read error: " (.getClass e) " - " (.getMessage e)))
                        nil))]
      (cond
        (valid-fn result) result
        (pos? n)          (do (Thread/sleep delay-ms) (recur (dec n)))
        :else             result))))

(defn- valid-config-response?
  "Firmware sends: result[0]=0x30 (initiator), result[1]=0x7F (verification), result[63]=0xFF (terminator)."
  [^bytes b]
  (and b
       (= (alength b) 64)
       (= (Byte/toUnsignedInt (aget b 0))  0x30)
       (= (Byte/toUnsignedInt (aget b 1))  0x7F)
       (= (Byte/toUnsignedInt (aget b 63)) 0xFF)))

(defn- valid-config-slice?
  "True if the given byte-array slice [off..off+63] is a valid READ_CONFIG
   response: initiator 0x30, verification 0x7F, terminator 0xFF at off+63."
  [^bytes buf off]
  (and (<= (+ off 64) (alength buf))
       (= (Byte/toUnsignedInt (aget buf off))         0x30)
       (= (Byte/toUnsignedInt (aget buf (+ off 1)))   0x7F)
       (= (Byte/toUnsignedInt (aget buf (+ off 63)))  0xFF)))

(defonce ^{:private true
           :doc "True after a request without a reply on the open board."}
  request-failed (atom false))

(defn- note-request-failed!
  "Mark an open board's link as failed. Call it on no reply to a command
  every connected board answers."
  []
  (when (= :connected (get-in @state/*state [:connection :status]))
    (reset! request-failed true)))

(defn- do-read-config
  "Read the complete configuration and return a 64-byte Byte array.
   v0.7+ firmware sends a single 64-byte packet. v0.5/v0.6 firmware
   (`config.c` `case READ_CONFIG`) loops `write_back_data(64)` four times,
   sending 4 × 64-byte packets back-to-back. A valid header is in the
   FIRST packet but a host's IN endpoint can deliver them in any order
   depending on URB queueing - if a host reads only one 64-byte URB it
   may land on a trailing zero packet and a parsed config silently
   reads as all zeroes. Drain the full 4-packet window on legacy boards
   and scan 64-byte slices for a valid `[0x30 0x7F ... 0xFF]` header."
  [fw-line]
  (let [read-len (if (= fw-line :legacy) 256 64)
        result   (.USBSID_rwconfigcommand
                  @drv-atom
                  (bit-and (.get Config$Cfg/READ_CONFIG) 0xff)
                  (int read-len)
                  (into-array Byte [(byte 0)]))]
    (cond
      (nil? result)           result
      (= (alength result) 64) result
      :else
      (let [off (->> (range 0 (- (alength result) 63) 64)
                     (filter (partial valid-config-slice? result))
                     first)]
        (if off
          (java.util.Arrays/copyOfRange ^bytes result (int off) (int (+ off 64)))
          ; No valid slice found - return first 64 bytes so the
          ; valid-config-response? guard in read-config! reports a clean
          ; "invalid response after retries" instead of a silent zeroed config.
          (java.util.Arrays/copyOfRange ^bytes result 0 64))))))

(defn- read-raw
  "Read the 64 byte reply of command byte `cmd`. Return nil on a timeout or a
  failed transfer."
  [cmd]
  (.USBSID_rwconfigcommand @drv-atom (bit-and (long cmd) 0xff) (int 64)
                           (into-array Byte [(byte 0)])))

(defn- read-version
  "Read the version string reply of command byte `cmd`. Return `error` on a
  reply of another command. Log and return nil on no reply."
  [label cmd error]
  (if-let [^bytes raw (read-raw cmd)]
    (let [rawversion (java.util.Arrays/copyOfRange raw 2 (+ 2 (Byte/toUnsignedInt (aget raw 1))))]
      (if (= (aget raw 0) (unchecked-byte cmd))
        (String. rawversion)
        error))
    (do (state/log! (str label ": no reply"))
        nil)))

(defn- do-read-pcbversion
  "Read, verify and return PCB version, nil on no reply"
  []
  (read-version "Read PCB version" (.get Config$Cfg/US_PCB_VERSION) "0.0-ERROR"))

(defn- do-read-fwversion
  "Read, verify and return FW version, nil on no reply"
  []
  (read-version "Read FW version" (.get Config$Cfg/USBSID_VERSION) "0.0.0-ERROR"))

;; US_FEATURES has no constant in the Java driver enum, use its raw command byte
(def features-cmd 0x82)

(defn- do-read-features
  "Read the compiled firmware feature byte (US_FEATURES 0x82). Return an
   unsigned int, or nil on timeout, short reply or firmware before 0.8.0."
  [fw-version]
  (when (model/fw-at-least? fw-version [0 8 0])
    (let [raw (.USBSID_rwconfigcommand
               @drv-atom
               features-cmd
               (int 64)
               (into-array Byte [(byte 0)]))]
      (when (and raw (pos? (alength ^bytes raw)))
        (Byte/toUnsignedInt (aget ^bytes raw 0))))))

;;; Board selection

;; Every Java call of this section sits in a jv-* fn, tests redefine those.

;; Driver version lookup, the jar has no manifest version

(defn jv-resource-version
  "Content of the `.driver-version` classpath resource written by the build, or nil."
  []
  (some-> (io/resource ".driver-version") slurp string/trim not-empty))

(defn jv-jar-name
  "File name of the jar that holds the driver classes, or nil."
  []
  (some-> (.getCodeSource (.getProtectionDomain USBSIDDevice))
          .getLocation
          io/as-file
          .getName))

(defn driver-version
  "Return the Java driver version string. Order: build resource, jar file
   name, \"unknown\". Never throws."
  []
  (or (try (jv-resource-version) (catch Throwable _ nil))
      (try (some->> (jv-jar-name)
                    (re-find #"usbsid-usb-driver-library-java-(.+)\.jar")
                    second)
           (catch Throwable _ nil))
      "unknown"))

(defn- jv-windows? [] (USBSIDDevice/isWinblows))

(defn- jv-setdriver [backend] (USBSIDDevice/setdriver_USBSID backend))

(defn- jv-enumerate [] (USBSIDDevice/enumerate_USBSID))

(defn- jv-getserial [] (USBSIDDevice/getserial_USBSID))

(defn- jv-settarget [serial] (USBSIDDevice/settargetserial_USBSID serial))

;; Read a driver flag, no USB traffic
(defn- jv-device-lost? [] (USBSIDDevice/isDeviceLost))

(defn- jv-open-error [] (USBSIDDevice/getopenerror_USBSID))

(defn- jv-exit [] (.USBSID_exit ^USBSID @drv-atom))

(defn- jv-sendconfig-arg
  "Send config command byte `cmd` with argument byte `arg`."
  [cmd arg]
  (.USBSID_sendconfigcommand ^USBSID @drv-atom (int cmd)
                             (into-array Byte [(cfg-byte arg)])))

(defn- jv-sendconfig
  "Send config command byte `cmd` with one zero argument."
  [cmd]
  (jv-sendconfig-arg cmd 0))

(defn- jv-sync-write [^bytes packet] (USBSIDDevice/syncWrite packet))

;; Reply timeout of a detect command, longer than any detection run
(def ^:private detect-reply-ms 10000)

(defn- jv-detect-read
  "Send detect command byte `cmd` with argument byte `arg`, return its 64 byte
  reply or nil on timeout or failure."
  [cmd arg]
  (try
    (USBSIDDevice/rwConfigCommandTimeout (int cmd) (int 64) (int detect-reply-ms)
                                         (into-array Byte [(cfg-byte arg)]))
    (catch RuntimeException _ nil)))

(defn- jv-bootloader []
  (USBSIDDevice/sendCommand (.get Cmd/BOOTLOADER) (into-array Byte [])))

(defonce ^{:private true
           :tag     ReentrantLock
           :doc     "Serialise enumeration, board open and board close."}
  board-io (ReentrantLock.))

(defmacro ^:private with-board-io
  "Run `body` while holding `board-io`, wait for it."
  [& body]
  `(do (.lock board-io)
       (try ~@body (finally (.unlock board-io)))))

(defn- usb-backend
  "Return Java driver backend name of the host platform."
  []
  (if (jv-windows?) "libusb-winusb" "usbx"))

(defn- device-info->board
  "Convert a driver DeviceInfo to a board map with both labels."
  [^USBSIDDevice$DeviceInfo info]
  (let [board {:serial  (.serial info)
               :product (.product info)
               :bus     (.bus info)
               :port    (.portPathString info)
               :index   (.index info)}]
    (assoc board
           :label       (boards/board-label board)
           :short-label (boards/short-board-label board))))

(defn list-boards
  "Return the attached boards in bus and port order as a vector of maps
  {:serial :product :bus :port :index :label :short-label}. Unreadable strings
  are empty. Open each board briefly to read the strings, claim none."
  []
  ; Windows: the driver default lists through UsbDk, select a connect backend
  (when (jv-windows?)
    (jv-setdriver (usb-backend)))
  (mapv device-info->board (jv-enumerate)))

(defn- log-opened-serial!
  "Log serial number of the open board."
  []
  (let [serial (jv-getserial)]
    (state/log! (str "Opened board serial: "
                     (if (string/blank? serial) "unreadable" serial)))))

(defonce ^{:private true
           :doc "Message of the last listing failure, nil after a success."}
  scan-error (atom nil))

(defn- scan-boards!
  "List boards into the state and update their selection, write on a change
  only. A failed listing keeps the previous list, a repeated failure is logged
  once, a pending board choice too. Return that list in the state."
  []
  (try
    (let [found     (list-boards)
          update-fn (fn [{:keys [selected]}]
                      {:detected found
                       :selected (boards/refreshed-selection found selected)})
          current   (:boards @state/*state)]
      (when (not= current (update-fn current))
        (swap! state/*state update :boards update-fn)
        (let [fresh (update-fn current)
              text  (fn [{:keys [detected selected]}]
                      (boards/choice-message detected selected))
              msg   (text fresh)]
          (when (and msg (not= msg (text current)))
            (state/log! msg))))
      (reset! scan-error nil))
    (catch Throwable t
      (let [msg (str "List boards error: " (.getName (class t))
                     " - " (.getMessage t))]
        (when (not= msg @scan-error)
          (reset! scan-error msg)
          (logging/severe "List boards error" t)
          (state/log! msg)))))
  (get-in @state/*state [:boards :detected]))

(defn- select-open-board!
  "Select an open board in `detected`, its own serial without a match. Skip
  an unreadable serial. Save nothing."
  [detected]
  (let [serial (jv-getserial)]
    (when-not (string/blank? serial)
      (let [board (or (first (filter #(boards/same-board? % {:serial serial})
                                     detected))
                      {:serial serial})]
        (swap! state/*state assoc-in [:boards :selected] (:serial board))))))

;;; Public driver API

(defn connected? [] (USBSIDDevice/isOpen))

(defn- refuse-offline
  "Log a refusal of `label` without an open board. Return `refused`."
  [label refused]
  (state/log! (str label " refused: no board connected"))
  refused)

(defn- with-board
  "Run `f` like `with-driver` when a board is open. Without one log a
  refusal and return `refused` (default false) from its future."
  ([label f] (with-board label false f))
  ([label refused f]
   (with-driver label
     (fn []
       (if (connected?)
         (f)
         (refuse-offline label refused))))))

(defn read-config-command
  "Read from USBSID config after a write config command. Return nil on a
  timeout or a failed transfer."
  [cmd & {:keys [a b c d]
          :or   {a 0 b 0 c 0 d 0}}]
  (let [result (.USBSID_rwconfigcommand
                @drv-atom
                cmd
                (int 64)
                (into-array Byte [(cfg-byte a) (cfg-byte b) (cfg-byte c) (cfg-byte d)]))]
    result
    #_(cond
        (nil? result)           result
        (= (alength result) 64) result
        :else
        (let [off (->> (range 0 (- (alength result) 63) 64)
                       (filter (partial valid-config-slice? result))
                       first)]
          (if off
            (java.util.Arrays/copyOfRange ^bytes result (int off) (int (+ off 64)))
            (java.util.Arrays/copyOfRange ^bytes result 0 64))))))

(defn read-config!
  "Read USBSID-Pico configuration. Dispatch parser on connected board's
   firmware-line so v0.5/v0.6 boards get the legacy byte map (PROJECT.md §9.0)."
  []
  (with-board "Read config"
    (fn []
      (state/log! "Reading configuration")
      (let [fw-line (current-fw-line)
            result  (read-with-retry #(do-read-config fw-line) valid-config-response? 3 50)]
        (when (nil? result)
          (note-request-failed!))
        (if (valid-config-response? result)
          (let [cfg (parse-config-bytes fw-line result)]
            (swap! state/*state assoc :config cfg :dirty false)
            (swap! state/*state assoc-in [:config :raw-config] result)
            (swap! state/*state assoc-in [:connection :config-status] :loaded)
            (swap! state/*state assoc-in [:connection :chipone] (get-in cfg [:socket-one :chiptype]))
            (swap! state/*state assoc-in [:connection :chiptwo] (get-in cfg [:socket-two :chiptype]))
            ; v1.5-only confirmation flow; legacy firmware never raises it
            ; (parser hard-sets `:need-confirmation false`) so the gate doubles
            ; as a fw capability check.
            (when (and (model/fw-supports? fw-line :need-confirmation)
                       (:need-confirmation cfg))
              (state/set-section! :sockets))
            (state/log! "Configuration loaded."))
          (state/log! "Read config: invalid response after retries"))))))

;; Public for tests.
(defn config-read-ready?
  "True when the firmware version string is valid and maps to a known
   firmware line. Gate the config read on this to pick a parser."
  [fw]
  (boolean (and (valid-fw-version? fw)
                (not= :unknown (state/fw-version->line fw)))))

(defn refresh-boards!
  "List attached boards into the state, in a future. Do nothing while a
  board is open."
  []
  (with-driver "Refresh boards"
    (fn []
      (with-board-io
        (when-not (connected?)
          (scan-boards!))))))

;; Public for tests.
(defn open-failure-text
  "Return log text of a failed board open for libusb error `code`."
  [code]
  (str "Connection failed - "
       (condp = code
         LibUsb/ERROR_BUSY   "board in use by another program"
         LibUsb/ERROR_ACCESS "no access to board, check permissions or other programs"
         "device not found")))

(defn- open-board!
  "Open a target board of the Java driver and read versions, features and
  config. Return true on a successful open."
  []
  (reset! drv-atom (USBSID.))
  (state/log! "Connecting to USBSID-Pico")
  (let [backend (usb-backend)
        _       (jv-setdriver backend)
        _       (state/log! (str "Backend set: " backend " - calling USBSID_init"))
        t0      (System/currentTimeMillis)
        result  (.USBSID_init @drv-atom)
        elapsed (- (System/currentTimeMillis) t0)
        _       (state/log! (format "USBSID_init returned %d in %dms" result elapsed))]
    (if (zero? result)
      (let [_   (log-opened-serial!)
            fw  (let [f (read-with-retry #(do-read-fwversion) valid-fw-version? 3 50)]
                  (if (valid-fw-version? f)
                    f
                    (do (Thread/sleep 250) ; board may still be settling, retry once
                        (read-with-retry #(do-read-fwversion) valid-fw-version? 3 50))))
            pcb (read-with-retry #(do-read-pcbversion) valid-pcb-version? 3 50)]
        (state/set-connection! :connected fw pcb)
        (when-let [feats (try (do-read-features fw)
                              (catch Exception e
                                (state/log! (str "Read features error: " (.getMessage e)))
                                nil))]
          (swap! state/*state assoc-in [:connection :features] feats)
          (state/log! (format "Firmware features: 0x%02X" feats)))
        (state/log! (format "Connected! FW: v%s PCB: v%s"
                            (or fw "unknown") (or pcb "unknown")))
        (when (= (current-fw-line) :legacy)
          (state/log!
           "Legacy firmware mode (v0.5/v0.6) - flipped / mixed / socket_change_detect / preset_auto_detect controls disabled"))
        (if (config-read-ready? fw)
          @(read-config!)
          (state/log! "Config read skipped: firmware version unknown"))
        ; ignore reads without a reply during the open
        (reset! request-failed false)
        true)
      (do (state/set-connection! :disconnected nil nil)
          (state/log! (open-failure-text (jv-open-error)))
          false))))

(defn cancel-reconnect!
  "Drop a pending automatic reconnect. Return true when one was pending."
  []
  (let [[old _] (swap-vals! state/*state dissoc :reconnect)]
    (when (:reconnect old)
      (state/log! "Automatic reconnect cancelled")
      true)))

(defn connect!
  "Connect to USBSID-Pico: list all boards, open a selected one, or the only
  one. With several boards refuse without a selection. Cancel a pending
  automatic reconnect."
  []
  (cancel-reconnect!) ; cancel at once: an attempt may hold board-io
  (with-driver "Connect"
    (fn []
      (with-board-io
        (cancel-reconnect!)
        (when-not (= :connected (get-in @state/*state [:connection :status]))
          (let [selected (get-in @state/*state [:boards :selected])
                detected (scan-boards!)
                {:keys [target refuse]}
                (boards/connect-plan detected selected)]
            (if refuse
              (state/log! refuse)
              (do
                ; the driver keeps its target between opens: set it every time
                (jv-settarget target)
                (when (open-board!)
                  (select-open-board! detected))))))))))

(defn- close-board!
  "Close an open board and reset the connection state. The caller holds
  `board-io`."
  []
  (state/log! "Disconnecting")
  ; Don't care for Exceptions on disconnect, stops flow otherwise
  (try (jv-exit) (catch Exception _ nil))
  (state/set-connection! :disconnected nil nil) ; Will also set config-loaded to nothing
  (swap! state/*state dissoc :net :net-ui)
  (reset! drv-atom nil)
  (reset! request-failed false)
  (state/log! "Disconnected."))

(defn disconnect!
  "Disconnect from USBSID-Pico. Cancel a pending automatic reconnect."
  []
  (let [cancelled? (cancel-reconnect!)] ; cancel at once: an attempt may hold board-io
    (with-driver "Disconnect"
      (fn []
        (with-board-io
          (let [late? (cancel-reconnect!)]
            ; skip the close after a cancelled wait without a board
            (when (or (connected?) (not (or cancelled? late?)))
              (close-board!))))))))


;;; Link monitor: board refresh, lost link and automatic reconnect

;; Run `link-tick!` once per `tick-ms` off the FX thread. Keep the pending
;; reconnect at state :reconnect as {:id :serial :from :deadline}. Never wait
;; for a board to return while holding `board-io`.

(def tick-ms
  "Period of `link-tick!` in ms."
  1000)

(def ^:private refresh-ticks
  "Ticks between two board listings while not connected."
  5)

(def ^:private reconnect-settle-ms
  "Wait before the first reconnect attempt: a rebooting board stays listed for
  a short while."
  2000)

(def ^:private reconnect-timeout-ms
  "Longest wait for a board to return."
  20000)

(defonce ^:private refresh-countdown (atom refresh-ticks))

(defonce ^:private reconnect-ids (atom 0))

(defn- now-ms
  "Monotonic time in ms."
  []
  (quot (System/nanoTime) 1000000))

(defn- await-board!
  "Arm an automatic reconnect to the board with serial `serial`. A blank serial
  arms nothing."
  [serial]
  (if (string/blank? serial)
    (state/log! "Board serial unreadable, no automatic reconnect")
    (let [now (now-ms)]
      (swap! state/*state assoc :reconnect
             {:id       (swap! reconnect-ids inc)
              :serial   serial
              :from     (+ now reconnect-settle-ms)
              :deadline (+ now reconnect-timeout-ms)})
      (state/log! (format "Waiting up to %d s for board %s"
                          (quot reconnect-timeout-ms 1000) serial)))))

(defn- close-and-await!
  "Close the open board and wait for it to return. Do nothing without a
  connection. The caller holds `board-io`."
  []
  (when (= :connected (get-in @state/*state [:connection :status]))
    ; read its serial first, the driver forgets it on close
    (let [serial (try (jv-getserial) (catch Throwable _ nil))]
      (close-board!)
      (await-board! serial))))

(defn- reconnect-after-reboot!
  "Close the rebooting board and wait for it to return."
  []
  (with-board-io
    (close-and-await!)))

(defn- reconnect-current?
  "True while the pending reconnect `id` is not cancelled or replaced."
  [id]
  (= id (get-in @state/*state [:reconnect :id])))

(defn- reconnect-open!
  "Open `board` for pending reconnect `id`. Close it again when the
  reconnect was cancelled during opening. The caller holds `board-io`."
  [id {:keys [serial]} detected]
  (state/log! (str "Reconnecting to board " serial))
  (try
    ; target the exact serial, with a single attached board too
    (jv-settarget serial)
    (open-board!)
    (catch Throwable t
      (logging/severe "Reconnect error" t)
      (state/log! (str "Reconnect error: " (.getName (class t))
                       " - " (.getMessage t)))))
  (cond
    (= :connected (get-in @state/*state [:connection :status]))
    (if (reconnect-current? id)
      (do (swap! state/*state dissoc :reconnect)
          (select-open-board! detected)
          (state/log! (str "Reconnected to board " serial)))
      (close-board!))

    ; close a half open board, it blocks a later open
    (connected?)
    (close-board!)))

(defn- give-up-text
  "Return a message for a reconnect to `serial` without success, `detected`
  being the last board list."
  [serial detected]
  (let [seconds (quot reconnect-timeout-ms 1000)
        others  (remove #(boards/same-board? % {:serial serial}) detected)]
    (cond
      (boards/reconnect-target detected serial)
      (format "Board %s did not open within %d s, not reconnected" serial seconds)

      (seq others)
      (format "Board %s not found, %s attached" serial
              (string/join ", " (map :label others)))

      :else
      (format "Board %s not found within %d s, not reconnected" serial seconds))))

(defn- reconnect-step!
  "Try the pending reconnect once, give up after its deadline. The caller holds
  `board-io`."
  []
  (let [{:keys [id serial from deadline]} (:reconnect @state/*state)]
    (when (and id (>= (now-ms) from))
      (let [detected (scan-boards!)
            board    (boards/reconnect-target detected serial)]
        (when (and board (reconnect-current? id))
          (reconnect-open! id board detected))
        (when (and (reconnect-current? id) (>= (now-ms) deadline))
          (swap! state/*state dissoc :reconnect)
          (state/log! (give-up-text serial detected)))))))

(defn- link-lost?
  "True when an open board stopped answering: the driver flag or a failed
  request."
  []
  (boolean (or @request-failed (jv-device-lost?))))

(defn reset-link-monitor!
  "Drop a pending reconnect and restart the refresh countdown."
  []
  (swap! state/*state dissoc :reconnect)
  (reset! refresh-countdown refresh-ticks)
  (reset! request-failed false)
  (reset! scan-error nil))

(defn link-tick!
  "One step of the link monitor, skipped while `board-io` is busy. Connected:
  on a lost link close the board and wait for it to return, never list
  devices. Pending reconnect: try it. Else count down and list the boards.
  Log and swallow every error: a throw ends a scheduled task."
  []
  (try
    (when (.tryLock board-io)
      (try
        (cond
          (connected?)
          (do (reset! refresh-countdown refresh-ticks)
              (when (and (= :connected (get-in @state/*state [:connection :status]))
                         (link-lost?))
                (state/log! "Connection to the board lost")
                (close-and-await!)))

          (:reconnect @state/*state)
          (do (reset! refresh-countdown refresh-ticks)
              (reconnect-step!))

          (not (pos? (swap! refresh-countdown dec)))
          (do (reset! refresh-countdown refresh-ticks)
              (scan-boards!)))
        (finally (.unlock board-io))))
    (catch Throwable t
      (logging/severe "Link monitor error" t))))

(defn single-config-item
  "Build the one-item config map for `path`/`value`. Merge the paired state
   from `current` where one SET_CONFIG command carries two settings: FMOpl
   (enabled + sidno) and clock (rate + lock)."
  [current path value]
  (let [cfgitem (cond-> {}
                  (= (count path) 1)
                  (assoc (first path) value)
                  (= (count path) 2)
                  (assoc-in [(first path) (second path)] value)
                  (= (count path) 3)
                  (assoc-in [(first path) (second path) (last path)] value)
                  :always
                  (assoc :singles true))]
    (cond-> cfgitem
      (= :fmopl (first path))
      (update :fmopl #(merge (get current :fmopl) %))
      (#{[:clock-rate] [:lock-clockrate]} path)
      (merge (into {} (remove (comp nil? val))
                   (select-keys current [:clock-rate :lock-clockrate]))
             cfgitem))))

(defn fmopl-write-plan
  "Decide the command plan for a single write of `path`/`value` against
   `current` config. Return {:send? bool :reread? bool :warn str-or-nil}.
   An FMOpl enable without SID number 1-4 is not sent (firmware would clear
   every FMOpl assignment). Any sent FMOpl write re-reads the board config."
  [current path value]
  (if (= :fmopl (first path))
    (let [fmopl   (:fmopl (single-config-item current path value))
          sidno   (:sidno fmopl)
          refuse? (and (true? (:enabled fmopl))
                       (not (and (integer? sidno) (<= 1 sidno 4))))]
      {:send?   (not refuse?)
       :reread? (not refuse?)
       :warn    (when refuse? "FMOpl needs a SID number 1-4")})
    {:send? true :reread? false :warn nil}))

(defn set-config!
  "Set (write) a single config item directly on change fw v0.7+ only"
  [path value]
  (with-board "Set config"
    (fn []
      (let [current         (get @state/*state :config)
            plan            (fmopl-write-plan current path value)
            cfgitem         (single-config-item current path value)
            commandlocation (get config-path->command-id path)
            cfgvec          (when (integer? commandlocation)
                              (config->commands* :v0_7 cfgitem))
            [a b c]         (when (integer? commandlocation)
                              (nth cfgvec commandlocation))]
        (when-let [w (:warn plan)]
          (state/log! (str "Warning: " w)))
        (when (and (:send? plan)
                   (integer? commandlocation)
                   (seq (filter-supported-commands
                         (get-in @state/*state [:connection :fw-version])
                         (get-in @state/*state [:connection :features])
                         [[a b c]])))
          (try
            (state/log! (str "Set configuration item: " (dissoc cfgitem :singles)))
            (set-cfg {:a a :b b :c c})
            (catch Exception e
              (state/log! (format "send-config! error [0x%X 0x%X 0x%X]: %s" a b c (.getMessage e)))
              (throw e)))
          (when (:reread? plan)
            @(read-config!)))))))

(defn write-config!
  "Write the current configuration to USBSID-Pico"
  []
  (with-board "Write config"
    (fn []
      (state/log! "Writing configuration")
      ; Change state _before_ writing the config in case of single thrown set_config exception
      (swap! state/*state assoc-in [:connection :config-status] :written)
      (send-config! (:config @state/*state))
      (state/log! "Configuration written."))))

(defn save-config!
  "Send a save to flash command to USBSID-Pico"
  []
  (with-board "Save config"
    (fn []
      (state/log! "Saving configuration (no reboot)")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/SAVE_NORESET) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (swap! state/*state assoc :dirty false)
      (swap! state/*state assoc-in [:connection :config-status] :saved)
      (state/log! "Configuration saved."))))

(defn save-reboot!
  "Send a save to flash and reboot command to USBSID-Pico"
  []
  (with-board "Save+reboot"
    (fn []
      (state/log! "Saving and rebooting board")
      (jv-sendconfig (bit-and (.get Config$Cfg/SAVE_CONFIG) 0xff))
      (state/log! "Saved. Board rebooting.")
      (reconnect-after-reboot!))))

(defn reset-config!
  "Send a reset config to default command to USBSID-Pico"
  []
  (with-board "Reset config"
    (fn []
      (state/log! "Resetting to default configuration")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/RESET_CONFIG) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/log! "Reset to defaults.")
      (Thread/sleep 500) ; Sleep a while, stay forever?
      @(read-config!))))

(defn apply-config!
  "Send apply config command to USBSID-Pico"
  []
  (with-board "Apply config"
    (fn []
      (state/log! "Applying configuration (no save)")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/APPLY_CONFIG) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (swap! state/*state assoc-in [:connection :config-status] :applied)
      (state/log! "Configuration applied."))))

(defn reload-config!
  []
  (with-board "Reload config"
    (fn []
      (state/log! "Reloading configuration from flash")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/RELOAD_CONFIG) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (Thread/sleep 200)
      @(read-config!)
      (state/log! "Configuration reloaded from flash."))))

(defn confirm-config!
  "Send CONFIG_ACK (0xFA), enables socket power regulators on v1.5+ boards.
   Clears need_confirmation flag after ACK."
  []
  (with-board "Confirm config"
    (fn []
      (state/log! "Sending CONFIG_ACK to board")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/CONFIG_ACK) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/set-config-value! [:need-confirmation] false)
      (swap! state/*state assoc-in [:connection :config-status] :confirmed)
      (state/log! "Configuration acknowledged. Socket power enabled."))))

(defn detect-replies?
  "True when firmware line `fw-line` replies 64 bytes to detect command byte
  `cmd` with argument byte `arg`. DETECT_SIDS replies on arg 0, DETECT_CLONES
  always, AUTO_DETECT on v0.7+ unless arg 1 (save and reboot)."
  [cmd arg fw-line]
  (condp = (bit-and (long cmd) 0xff)
    (bit-and (.get Config$Cfg/DETECT_SIDS) 0xff)   (zero? arg)
    (bit-and (.get Config$Cfg/DETECT_CLONES) 0xff) true
    (bit-and (.get Config$Cfg/AUTO_DETECT) 0xff)   (and (not= fw-line :legacy) (not= arg 1))
    false))

(defn- run-detect!
  "Send detect command byte `cmd` with argument 0. Read and check its reply
  when firmware sends one, else wait `wait-ms`."
  [label cmd wait-ms]
  (let [cmd (bit-and (long cmd) 0xff)]
    (if (detect-replies? cmd 0 (current-fw-line))
      (when-not (valid-config-response? (jv-detect-read cmd 0))
        (state/log! (str label ": no valid reply")))
      (do (jv-sendconfig cmd)
          (Thread/sleep (long wait-ms))))))

(defn auto-detect!
  "Run AUTO_DETECT (0x5B): detects chip + SID types, saves, applies. Doesn't reboot!"
  []
  (with-board "Auto detect"
    (fn []
      (state/log! "Starting auto-detection (chip + SID types)")
      (run-detect! "Auto detect" (.get Config$Cfg/AUTO_DETECT) 3000)
      (state/log! "Auto-detection complete. Reading updated config")
      @(read-config!))))

(defn detect-sids!
  "Send SID detect command to USBSID-Pico"
  []
  (with-board "Detect SIDs"
    (fn []
      (state/log! "Detecting SID types (this may take a moment)")
      (run-detect! "Detect SIDs" (.get Config$Cfg/DETECT_SIDS) 3000)
      (state/log! "Detection complete.")
      @(read-config!))))

(defn detect-clones!
  "Send Clone detect command to USBSID-Pico"
  []
  (with-board "Detect clones"
    (fn []
      (state/log! "Detecting clone SID types")
      (run-detect! "Detect clones" (.get Config$Cfg/DETECT_CLONES) 2000)
      (state/log! "Clone detection complete.")
      @(read-config!))))

(defn test-all-sids!
  "Send test all SIDs command to USBSID-Pico"
  []
  (with-board "Test all SIDs"
    (fn []
      (state/log! "Running test on all SIDs (long)")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/TEST_ALLSIDS) 0xff)
       (into-array Byte [(cfg-byte 0)])))))

(defn test-sid!
  "Run test on SID n (1-4)."
  [n]
  (with-board (str "Test SID " n)
    (fn []
      (state/log! (str "Running test on SID " n " (long)"))
      (let [cmd (case n
                  1 Config$Cfg/TEST_SID1
                  2 Config$Cfg/TEST_SID2
                  3 Config$Cfg/TEST_SID3
                  4 Config$Cfg/TEST_SID4
                  Config$Cfg/TEST_SID1)]
        (.USBSID_sendconfigcommand
         @drv-atom
         (bit-and (.get cmd) 0xff)
         (into-array Byte [(cfg-byte 0)]))))))

(defn stop-tests!
  "Send stop tests command to USBSID-Pico"
  []
  (with-board "Stop tests"
    (fn []
      (state/log! "Stopping all SID tests")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/STOP_TESTS) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/log! "Tests stopped."))))

(defn restart-bus!
  "Send restart bus command to USBSID-Pico"
  []
  (with-board "Restart bus"
    (fn []
      (state/log! "Restarting DMA & PIO bus")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/RESTART_BUS) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/log! "Bus restarted."))))

(defn restart-clk!
  "Send restart clock command to USBSID-Pico"
  []
  (with-board "Restart clock"
    (fn []
      (state/log! "Restarting PIO clocks")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/RESTART_BUS_CLK) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/log! "Clock restarted."))))

(defn sync-pios!
  "Send synchronise PIO's command to USBSID-Pico"
  []
  (with-board "Sync PIOs"
    (fn []
      (state/log! "Syncing PIO clocks")
      (.USBSID_sendconfigcommand
       @drv-atom
       (bit-and (.get Config$Cfg/SYNC_PIOS) 0xff)
       (into-array Byte [(cfg-byte 0)]))
      (state/log! "PIOs synced."))))

(defn reset-sids!
  "Send reset SIDs command to USBSID-Pico"
  []
  (with-board "Reset SIDs"
    (fn []
      (state/log! "Resetting SID chips")
      (.USBSID_reset @drv-atom (byte 0))
      (state/log! "SIDs reset."))))

(defn reset-sid-registers!
  "Send reset all SID registers command (RESET_SID 0x0E with arg 1) to USBSID-Pico"
  []
  (with-board "Reset SID registers"
    (fn []
      (state/log! "Resetting SID registers")
      (.USBSID_resetallregisters @drv-atom)
      (state/log! "SID registers reset."))))

(defn- command-packet
  "Return packet bytes of a board command: header byte for `cmd`, argument,
   zero."
  [cmd arg]
  (byte-array [(unchecked-byte (bit-or (bit-shift-left (long (.get Cmd/COMMAND)) 6) (long cmd)))
               (unchecked-byte arg)
               (byte 0)]))

(defn mute-sids!
  "Mute (MUTE 0x0C) or unmute (UNMUTE 0x0D) all SIDs. Argument 1 keeps volume
   writes at 0 until an unmute, which restores the volume. Not saved."
  [mute?]
  (with-board (if mute? "Mute SIDs" "Unmute SIDs")
    (fn []
      (jv-sync-write (command-packet (if mute? (.get Cmd/MUTE) (.get Cmd/UNMUTE)) 1))
      (state/log! (if mute? "SIDs muted" "SIDs unmuted")))))

(defn- read-back-config
  "Read the board config again and return it parsed, nil without a valid reply.
   Leave the state unchanged."
  []
  (let [fw-line (current-fw-line)
        result  (read-with-retry #(do-read-config fw-line) valid-config-response? 3 50)]
    (when (valid-config-response? result)
      (parse-config-bytes fw-line result))))

(defn hotflip-sockets!
  "Swap SID addresses of both sockets at once (HOTFLIP_SOCKETS 0x4F), firmware
   0.7.0 and newer, not with mirrored sockets. The board resets SID registers
   and does not save. Read the config back and update only SID ids,
   addresses and the flipped setting: firmware up to 0.9.0 keeps that setting
   as it was."
  []
  (with-board "Hotflip sockets"
    (fn []
      (cond
        (not (model/fw-supports? (current-fw-line) :flipped))
        (state/log! "Hotflip sockets needs firmware 0.7.0 or newer")

        (get-in @state/*state [:config :mirrored])
        (state/log! "Hotflip sockets is not available while Mirrored is on")

        :else
        (do
          (jv-sendconfig (bit-and (.get Config$Cfg/HOTFLIP_SOCKETS) 0xff))
          (if-let [cfg (read-back-config)]
            (do (doseq [socket [:socket-one :socket-two]
                        sid    [:sid1 :sid2]
                        k      [:id :addr]
                        :let   [path [socket sid k]]]
                  (state/set-config-value! path (get-in cfg path)))
                (state/set-config-value! [:flipped] (boolean (:flipped cfg)))
                (state/log! "Sockets flipped"))
            (state/log! "Sockets flipped, no valid config reply to read the addresses")))))))

(defn toggle-audio!
  "Toggle the audio switch between stereo and mono (TOGGLE_AUDIO 0x88), PCB
   v1.3+ only. The board switches at once without a save and ignores it while
   the audio switch is locked. Read the config back and update only
   `:stereo-en`: firmware before 0.9.0 leaves that setting unchanged."
  []
  (with-board "Toggle audio switch"
    (fn []
      (if (get-in @state/*state [:config :lock-audio-sw])
        (state/log! "Audio switch is locked, not toggled")
        (let [old (boolean (get-in @state/*state [:config :stereo-en]))]
          (jv-sendconfig (bit-and (.get Config$Cfg/TOGGLE_AUDIO) 0xff))
          (if-let [cfg (read-back-config)]
            (let [new (boolean (:stereo-en cfg))]
              (if (= new old)
                (state/log! "Audio switch toggled, Stereo Mode setting unchanged")
                (do (state/set-config-value! [:stereo-en] new)
                    (state/log! (str "Audio switch toggled to " (if new "stereo" "mono"))))))
            (state/log! "Audio switch toggled, no valid config reply to read its state")))))))

;; LINK_CLOCK has no constant in the Java driver enum, use its raw command byte
(def link-clock-cmd 0x84)

(defn set-clock-link!
  "Enable or disable the clock link (LINK_CLOCK 0x84). The firmware only saves
   and reboots when its value changes; disconnect on a changed value and wait
   for the board to return."
  [enabled]
  (with-board "Clock link"
    (fn []
      (let [new (if enabled 1 0)
            old (if (get-in @state/*state [:config :clock-link]) 1 0)]
        (state/log! (str "Setting clock link " (if enabled "ON" "OFF")))
        (jv-sendconfig-arg link-clock-cmd new)
        (when (not= new old)
          (state/log! "Clock link changed, board saves and reboots (USB will disconnect)")
          (Thread/sleep 100)
          (reconnect-after-reboot!))))))

;; SET_MIDI_UART has no constant in the Java driver enum of older jars, use its raw command byte
(def midi-uart-cmd 0x63)

(defn set-midi-uart!
  "Enable or disable MIDI UART in on `gpio` (SET_MIDI_UART 0x63, arg 1 = 0/1,
   arg 2 = GPIO). The firmware only saves and reboots when its value changes;
   disconnect on a changed value and wait for the board to return."
  [enabled gpio]
  (with-board "MIDI UART in"
    (fn []
      (let [new-en  (boolean enabled)
            old     (get-in @state/*state [:config :midi-uart])
            changed (or (not= new-en (boolean (:enabled old)))
                        (and new-en (not= gpio (:gpio old))))]
        (state/log! (str "Setting MIDI UART in " (if new-en "ON" "OFF") " on GPIO " gpio))
        (.USBSID_sendconfigcommand ^USBSID @drv-atom (int midi-uart-cmd)
                                   (into-array Byte [(cfg-byte (if new-en 1 0))
                                                     (cfg-byte gpio)]))
        (when changed
          (state/log! "MIDI UART in changed, board saves and reboots (USB will disconnect)")
          (Thread/sleep 100)
          (reconnect-after-reboot!))))))

;; MIDI state and C64 MIDI app commands. Firmware sends no reply: log
;; the send only. C64 app ids have no constant in the Java driver enum.
(def start-c64-midiapp-cmd   0x6D)
(def stop-c64-midiapp-cmd    0x6E)
(def restart-c64-midiapp-cmd 0x6F)

(defn- send-gated!
  "Send command bytes `cmds` in order, each with one zero argument, when the
   connection supports capability `cap`. Log the send, or its refusal. Return a
   future of true when sent, false when refused."
  [label cap & cmds]
  (with-board label
    (fn []
      (if (model/supports? (get @state/*state :connection) cap)
        (do
          (doseq [cmd cmds]
            (.USBSID_sendconfigcommand @drv-atom (bit-and cmd 0xff)
                                       (into-array Byte [(cfg-byte 0)])))
          (state/log! (str label " sent"))
          true)
        (do
          (state/log! (str label " not supported by this board"))
          false)))))

(defn midi-load-state!
  "Load the MIDI state from flash into memory (LOAD_MIDI_STATE)."
  []
  (send-gated! "Load MIDI state" :midi-state
               (.get Config$Cfg/LOAD_MIDI_STATE)))

(defn midi-save-state!
  "Save the MIDI state from memory to flash (SAVE_MIDI_STATE)."
  []
  (send-gated! "Save MIDI state" :midi-state
               (.get Config$Cfg/SAVE_MIDI_STATE)))

(defn midi-reset-state!
  "Reset the MIDI state to defaults and erase its flash slots (RESET_MIDI_STATE)."
  []
  (send-gated! "Reset MIDI state" :midi-state
               (.get Config$Cfg/RESET_MIDI_STATE)))

(defn c64-midiapp-start!
  "Stop a running app, then start the configured C64 MIDI app
   (STOP_C64_MIDIAPP, START_C64_MIDIAPP). Firmware ignores a lone START while
   an app runs."
  []
  (send-gated! "Start C64 MIDI app" :c64-app
               stop-c64-midiapp-cmd start-c64-midiapp-cmd))

(defn c64-midiapp-stop!
  "Stop the configured C64 MIDI app (STOP_C64_MIDIAPP)."
  []
  (send-gated! "Stop C64 MIDI app" :c64-app stop-c64-midiapp-cmd))

(defn c64-midiapp-restart!
  "Restart the configured C64 MIDI app (RESTART_C64_MIDIAPP)."
  []
  (send-gated! "Restart C64 MIDI app" :c64-app restart-c64-midiapp-cmd))

;; Network commands. Writes have no reply. A PSK stays inside a frame
;; vector of one apply call: it never reaches state or the log.

(defn- net-supported?
  []
  (model/supports? (get @state/*state :connection) :net))

;; One USB packet: config header, command byte, up to 62 argument bytes
(def ^:private config-packet-max 64)

(defn config-packet
  "Return config packet bytes of frame [cmd arg...]: header byte, frame bytes,
  zero padded to 6 bytes. Throw ex-info above one 64 byte packet."
  [frame]
  (let [header (bit-or (bit-shift-left (long (.get Cmd/COMMAND)) 6)
                       (long (.get Cmd/CONFIG)))
        body   (into [header] (map #(bit-and (long %) 0xff)) frame)
        n      (count body)]
    (when (> n config-packet-max)
      (throw (ex-info (str "config packet too long, limit " config-packet-max " bytes")
                      {:length n})))
    (byte-array (map unchecked-byte (concat body (repeat (- 6 n) 0))))))

(defn- send-frame!
  "Send one network frame [cmd arg...] as one whole packet."
  [frame]
  (jv-sync-write (config-packet frame)))

(defn- usbnet-supported?
  []
  (model/supports? (get @state/*state :connection) :usbnet))

(defn- read-ipcfg
  "Return address map of a USB network build (0x7F) with :usbnet-build set,
  an empty map on another build, nil on an invalid reply."
  []
  (if-not (usbnet-supported?)
    {}
    (some-> (net/parse-ipcfg (read-raw net/cmd-usbnet-ipcfg))
            (assoc :usbnet-build true))))

(defn- do-read-net
  "Read 0x7A, 0x70 and 0x7B, plus 0x7F on a USB network build, store the
   merged map at state :net and return it. Return nil when a netcfg or address
   reply stays invalid."
  []
  (let [reply (atom nil)
        cfg   (read-with-retry #(net/parse-netcfg
                                 (reset! reply (read-raw net/cmd-read-netcfg)))
                               some? 3 50)]
    (when (and (nil? cfg) (nil? @reply))
      (note-request-failed!))
    (if-let [ipcfg (when cfg (read-ipcfg))]
      (let [status (net/parse-status (read-raw net/cmd-wifi-status))
            ip     (net/parse-ip (read-raw net/cmd-wifi-read-ip))
            m      (assoc (merge cfg ipcfg) :status status :ip ip)
            usb?   (:usbnet-build m)]
        (swap! state/*state assoc :net m)
        (state/log! (format "Network config read: %s %s, NSD %s, port %d"
                            (if usb? "USB network" "WiFi")
                            (if (if usb? (:usbnet cfg) (:wifi cfg)) "on" "off")
                            (if (:nsd cfg) "on" "off")
                            (:port cfg)))
        m)
      (do (state/log! "Network config read: invalid response after retries")
          nil))))

(defn- net-refused
  [label]
  (state/log! (str label " not supported by this board"))
  false)

(defn- build-form
  "Form without the fields this build does not take: WiFi ones without :wifi,
  USB network ones without :usbnet."
  [form]
  (let [connection (get @state/*state :connection)]
    (cond-> form
      (not (model/supports? connection :wifi))
      (dissoc :ssid :psk :wifi :bt-nsd)
      (not (model/supports? connection :usbnet))
      (dissoc :usbnet-ip-mode :static-ip :netmask :gateway))))

(defn read-net!
  "Read the network config, WiFi status and IP into state :net (READ_NETCFG,
   WIFI_STATUS, WIFI_READ_IP). Return a future of the map, or nil."
  []
  (with-board "Read network"
    (fn []
      (if (net-supported?)
        (do-read-net)
        (net-refused "Read network")))))

(defn apply-net!
  "Apply a staged network `form` (see usbsid.net/apply-plan): send the
   changed fields in order, WIFI_APPLY last, then re-read. Return a future
   of true when frames were sent, false when refused or nothing changed."
  [form]
  (with-board "Apply network"
    (fn []
      (if-not (net-supported?)
        (net-refused "Apply network")
        (let [form   (build-form form)
              errors (net/form-errors form)]
          (if (seq errors)
            (do (state/log! (str "Apply network refused: invalid "
                                 (string/join ", " (map name (keys errors)))))
                false)
            (if-let [board (or (:net @state/*state) (do-read-net))]
              (let [plan (net/apply-plan board form)]
                (if (empty? plan)
                  (do (state/log! "Apply network: no changes") false)
                  (do
                    (doseq [frame plan]
                      (send-frame! frame)
                      (state/log! (net/frame-label frame))
                      (Thread/sleep 50))
                    (Thread/sleep 100)
                    (do-read-net)
                    true)))
              (do (state/log! "Apply network refused: network config not read")
                  false))))))))

(defn forget-net!
  "Reset the stored network credentials and settings (WIFI_FORGET), then
   re-read. Return a future of true when sent."
  []
  (with-board "Forget network"
    (fn []
      (if-not (net-supported?)
        (net-refused "Forget network")
        (do (send-frame! net/forget-frame)
            (state/log! (net/frame-label net/forget-frame))
            (Thread/sleep 150)
            (do-read-net)
            true)))))

(defn set-bt-nsd!
  "Enable or disable Bluetooth NSD (BT_NSD_ENABLE), then re-read. The board
   saves at once. Return a future of true when sent."
  [enabled]
  (with-board "Bluetooth NSD"
    (fn []
      (if-not (model/supports? (get @state/*state :connection) :bt-nsd)
        (net-refused "Bluetooth NSD")
        (let [frame (net/bt-nsd-frame enabled)]
          (send-frame! frame)
          (state/log! (net/frame-label frame))
          (Thread/sleep 150)
          (do-read-net)
          true)))))

(defn set-usbnet!
  "Switch USB network on or off (SET_USBNET). Firmware saves and reboots on a
  changed value: send only a changed one, then wait for board to return.
  Return a future of true when sent."
  [enabled]
  (with-board "USB network"
    (fn []
      (if-not (usbnet-supported?)
        (net-refused "USB network")
        (if-let [board (or (:net @state/*state) (do-read-net))]
          (if (= (boolean enabled) (:usbnet board))
            (do (state/log! "USB network: no change") false)
            (let [frame (net/set-usbnet-frame enabled)]
              (send-frame! frame)
              (state/log! (net/frame-label frame))
              (state/log! "USB network changed, board saves and reboots (USB will disconnect)")
              (Thread/sleep 100)
              (reconnect-after-reboot!)
              true))
          (do (state/log! "USB network refused: network config not read")
              false))))))

(defn reset-mcu!
  "Send reboot command to USBSID-Pico"
  []
  (with-board "Reset MCU"
    (fn []
      (state/log! "Resetting MCU (USB will disconnect)")
      (jv-sendconfig (bit-and (.get Config$Cfg/RESET_USBSID) 0xff))
      (state/log! "MCU reset.")
      (reconnect-after-reboot!)
      true)))

(defn bootloader!
  "Send restart too bootloader command to USBSID-Pico"
  []
  (with-board "Bootloader"
    (fn []
      (state/log! "Entering bootloader mode (USB will disconnect)")
      ; hold board-io across both calls to prevent a lost link report
      (with-board-io
        (jv-bootloader)
        (cancel-reconnect!)
        (close-board!))
      (state/log! "Board in bootloader mode. Flash new firmware, then reconnect."))))

(def ^:private preset->cfg
  "Maps preset key to [Config$Cfg cmd-byte arg-byte].
   SINGLE_SID   arg 0=socket1, 1=socket2 (firmware buffer[1]).
   MIRRORED_SID arg 0=single,  1=dual    (firmware buffer[1])."
  {:single-s1     [Config$Cfg/SINGLE_SID     0]
   :single-s2     [Config$Cfg/SINGLE_SID     1]
   :dual-s1       [Config$Cfg/DUAL_SOCKET1   0]
   :dual-s2       [Config$Cfg/DUAL_SOCKET2   0]
   :dual-both     [Config$Cfg/DUAL_SID       0]
   :triple-s1     [Config$Cfg/TRIPLE_SID     0]
   :triple-s2     [Config$Cfg/TRIPLE_SID_TWO 0]
   :quad          [Config$Cfg/QUAD_SID       0]
   :mirrored      [Config$Cfg/MIRRORED_SID   0]
   :mirrored-dual [Config$Cfg/MIRRORED_SID   1]
   :dual-flipped  [Config$Cfg/DUAL_FLIPPED   0]
   :quad-flipped  [Config$Cfg/QUAD_FLIPPED   0]
   :quad-mixed    [Config$Cfg/QUAD_MIXED     0]
   :quad-flipmix  [Config$Cfg/QUAD_FLIPMIX   0]})

(defn apply-preset!
  "Send direct preset command to board, then read config back."
  [preset-key]
  (with-board "Apply preset"
    (fn []
      (if-let [[cmd arg] (get preset->cfg preset-key)]
        (do
          (state/log! (str "Applying preset: " (name preset-key) ""))
          (.USBSID_sendconfigcommand @drv-atom
                                     (bit-and (.get cmd) 0xff)
                                     (into-array Byte [(cfg-byte arg)]))
          (Thread/sleep 100)
          (state/log! "Preset applied. Reading updated config")
          @(read-config!))
        (state/log! (str "Preset " (name preset-key) " has no direct command"))))))


;;; Clone chip commands and raw bus adapter

;; Every Java call of this section sits in a jv-* fn, tests redefine those.

(defn- jv-caps [socket sid]
  (.USBSID_clonegetcaps ^USBSID @drv-atom (int socket) (int sid)))

(defn- jv-set-sidtype [socket sid type variant]
  (.USBSID_clonesetsidtype ^USBSID @drv-atom (int socket) (int sid) (int type) (int variant)))

(defn- jv-sync [mask]
  (.USBSID_clonesync ^USBSID @drv-atom (int mask)))

(defn- jv-configack []
  (read-raw (.get Config$Cfg/READ_CONFIGACK)))

(defn- jv-read [addr]
  (.USBSID_read ^USBSID @drv-atom (int addr)))

(defn- jv-async-write [packet]
  (USBSIDDevice/asyncWrite ^bytes packet))

(defn- sleep-ms [ms]
  (Thread/sleep (long ms)))

(def ^:private clone-status-texts
  {0    "Applied and verified"
   1    "Invalid socket, SID, type or variant"
   2    "The socket holds a real, unknown or unsupported chip"
   3    "The chip cannot do this type, SID, variant or action"
   4    "The live probe found another chip than configured"
   5    "The chip readback differs, the previous type is restored"
   6    "The chip sequence or the config flash readback failed"
   7    "The bus is busy or the config awaits a confirmation, retry later"
   8    "The socket or SID slot is disabled"
   0xFF "Not selected"})

(defn clone-status->text
  "Return the display text of CloneStatus code `status`. A nil status stands
  for firmware without clone commands, or no reply."
  [status]
  (if (nil? status)
    "The firmware has no clone chip commands or sent no reply"
    (get clone-status-texts status (str "Unknown clone status " status))))

(defn- clone-available?
  "Return true when a board is open and its firmware version supports clone
  chip commands."
  []
  (and (some? @drv-atom)
       (model/supports? (:connection @state/*state) :clone)))

(def ^:private persistence-keys {0 :volatile 1 :auto 2 :explicit})

(def ^:private caps-flag-bits
  [[0x01 :sid-ok] [0x02 :fm-per-sid] [0x04 :fm-no-verify] [0x08 :set-type]
   [0x10 :read-type] [0x20 :save] [0x40 :raw] [0x80 :skpico-u64]])

(defn- mask->sid-types
  "Return the SID type keys of type mask `mask`, bit n = SIDType id n."
  [mask]
  (vec (for [{:keys [key id]} model/sid-types
             :when (and (>= id 2) (bit-test mask id))]
         key)))

(defn parse-clone-caps
  "Convert a `usbsid.Config$CloneCaps` to a map, nil for nil. Keys:
  `:chip-type` id, `:chip` key, `:sid-types` (`:mos8580` `:mos6581` `:fmopl`),
  `:variants-8580`, `:variants-6581` and `:variants-fmopl` masks,
  `:persistence` (`:volatile` `:auto` `:explicit`), `:flags` set (with
  `:skpico-u64` for SIDKick-pico Ultimate64 firmware), `:flag-bits`,
  `:status` and `:ok` (status is CLONE_OK)."
  [^usbsid.Config$CloneCaps caps]
  (when caps
    (let [flags (.flags caps)]
      {:chip-type      (.chipType caps)
       :chip           (:key (get model/chip-type-by-id (.chipType caps)))
       :sid-types      (mask->sid-types (.sidTypes caps))
       :variants-8580  (.variants8580 caps)
       :variants-6581  (.variants6581 caps)
       :variants-fmopl (.variantsFMOpl caps)
       :persistence    (get persistence-keys (.persistence caps) :unknown)
       :flags          (into #{} (keep (fn [[bit k]] (when (pos? (bit-and flags bit)) k)))
                             caps-flag-bits)
       :flag-bits      flags
       :status         (.status caps)
       :ok             (zero? (.status caps))})))

(defn clone-caps
  "Read the clone capabilities of SID `sid` (1 or 2) in socket `socket` (1 or
  2), see `parse-clone-caps`. Return nil on bad arguments, firmware without
  clone commands, no reply or an error. Blocks up to 2 s: call it off the FX
  thread."
  [socket sid]
  (when (and (#{1 2} socket) (#{1 2} sid) (clone-available?))
    (try
      (parse-clone-caps (jv-caps socket sid))
      (catch Exception e
        (state/log! (str "Clone caps error: " (.getMessage e)))
        nil))))

(defn config-acknowledged?
  "Return true when the board waits for no config acknowledge (READ_CONFIGACK
  replies 0), false when it waits, nil on no reply. Boards before PCB v1.5
  always answer 0."
  []
  (try
    (let [raw (jv-configack)]
      (when (nil? raw)
        (note-request-failed!))
      (when (and raw (pos? (alength ^bytes raw)))
        (zero? (aget ^bytes raw 0))))
    (catch Exception _ nil)))

(defn- with-bus-lock
  "Call `f` while holding the bus lock. Return `::busy` when another thread
  holds it."
  [f]
  (let [^java.util.concurrent.locks.ReentrantLock lock bus/bus-lock]
    (if (.tryLock lock)
      (try (f) (finally (.unlock lock)))
      ::busy)))

(defn- clone-command!
  "Run `f` (returns a result map) under the bus lock. Return a refusal map
  without clone command support or on a busy bus, and an error map when `f`
  throws. Never throw."
  [label f]
  (let [refuse (fn [reason msg]
                 (state/log! (str label ": " msg))
                 {:ok false :status nil :error reason :message msg})]
    (try
      (if-not (clone-available?)
        (refuse :no-clone-fw (clone-status->text nil))
        (let [r (with-bus-lock f)]
          (if (= ::busy r)
            (refuse :busy (bus/reason->text :busy))
            r)))
      (catch Throwable t
        (logging/severe (str label " error") t)
        (refuse :exception (str (.getName (class t)) " - " (.getMessage t)))))))

(def ^:private clone-offline
  "Clone command result without an open board."
  {:ok false :status nil :error :no-board :message "No board connected"})

(defn clone-set-sidtype!
  "Request SID type id `type` (2 8580, 3 6581, 4 FMOpl) with chip variant
  `variant` for SID `sid` of socket `socket` (CLONE_SET_SIDTYPE). Return a
  future of `{:ok :status :message}`, plus `:type :variant :persisted` on a
  reply. The caller reads board config back after an `:ok` result."
  [socket sid type variant]
  (with-board "Clone set SID type" clone-offline
    (fn []
      (if-not (and (#{1 2} socket) (#{1 2} sid))
        {:ok false :status 1 :message (clone-status->text 1)}
        (clone-command!
         "Clone set SID type"
         (fn []
           (state/log! (format "Setting clone SID type: socket %d SID %d type %d variant %d"
                               socket sid type variant))
           (let [^usbsid.Config$CloneResult r (jv-set-sidtype socket sid type variant)]
             (if (nil? r)
               (do (state/log! "Clone set SID type: no reply")
                   {:ok false :status nil :message (clone-status->text nil)})
               (let [status (.status r)]
                 (state/log! (str "Clone set SID type: " (clone-status->text status)))
                 {:ok        (zero? status)
                  :status    status
                  :type      (.type r)
                  :variant   (.variant r)
                  :persisted (.persisted r)
                  :message   (clone-status->text status)})))))))))

(def ^:private sync-positions
  "Socket key, SID key and SID number of each CLONE_SYNC reply byte."
  [[:socket-one :sid1 1] [:socket-one :sid2 2]
   [:socket-two :sid1 1] [:socket-two :sid2 2]])

(defn- board-config
  "Return the board config of state `s`. A config with unwritten changes is
  parsed from its raw reply, nil without one."
  [s]
  (if-not (:dirty s)
    (:config s)
    (when-let [raw (get-in s [:config :raw-config])]
      (parse-config-bytes (current-fw-line) raw))))

(defn- sid-absent?
  "Return true when `config` shows no SID at the sync position: socket
  disabled, no second SID or type N/A. An unknown socket counts as present."
  [config [socket-key sid-key sid]]
  (let [socket (get config socket-key)]
    (boolean
     (and socket
          (or (false? (:enabled socket))
              (and (= 2 sid) (false? (:dualsid socket)))
              (= :na (get-in socket [sid-key :type])))))))

(defn- sync-result
  "Return a `clone-sync!` result map of four `statuses` and the board
  `config`."
  [statuses config]
  (let [failing (first (for [[st pos] (map vector statuses sync-positions)
                             :when (not (or (#{0 0xFF} st)
                                            (sid-absent? config pos)))]
                         st))
        synced? (boolean (some #{0} statuses))
        ok      (and synced? (nil? failing))
        message (cond
                  ok      "Chips synced"
                  failing (clone-status->text failing)
                  :else   "Nothing synced: no selected SID reports OK")]
    {:ok       ok
     :status   (or failing (if synced? 0 8))
     :statuses statuses
     :messages (mapv clone-status->text statuses)
     :message  message}))

(defn clone-sync!
  "Push SID types of the board to clone chips of sockets in bit mask
  `socket-mask` (bit 0 socket 1, bit 1 socket 2, 0 both) (CLONE_SYNC). Return
  a future of `{:ok :status :statuses :messages :message}`: `:statuses` holds
  four codes (socket 1 SID 1, socket 1 SID 2, socket 2 SID 1, socket 2
  SID 2, 0xFF = not selected), `:status` the first failing code or 0, 8 when no
  SID synced. A code of a SID absent from board config is no failure.
  Blocks up to 30 s. The caller reads board config back afterwards."
  [socket-mask]
  (with-board "Clone sync" clone-offline
    (fn []
      (if-not (and (integer? socket-mask) (<= 0 socket-mask 3))
        {:ok false :status 1 :message (clone-status->text 1)}
        (clone-command!
         "Clone sync"
         (fn []
           (state/log! (format "Syncing clone chips, socket mask %d" socket-mask))
           (let [config (board-config @state/*state)
                 r      (jv-sync socket-mask)]
             (if (nil? r)
               (do (state/log! "Clone sync: no reply")
                   {:ok false :status nil :message (clone-status->text nil)})
               (let [result (sync-result (vec r) config)]
                 (state/log! (str "Clone sync: " (if (:ok result) "done" (:message result))))
                 result)))))))))

;; Raw bus adapter. The ring buffer is not used: a batch goes out as one
;; packet, built like a driver thread builds it, through an identical
;; asynchronous transfer.

(def ^:private read-timeout-ms
  "Wait for a SID read reply. The driver bounds a read at 1 s, its usbx
  backend can add one transfer timeout slice (5 s)."
  1500)

(defn clone-write-packet
  "Build the 64 byte CYCLED_WRITE packet of `writes`, 1 to 15 `[addr val
  cycles]` triples. Throw `ex-info` on an empty or oversized batch or a value
  out of range."
  [writes]
  (let [n (count writes)]
    (when-not (<= 1 n bus/max-batch)
      (throw (ex-info (format "batch of %d writes, need 1 to %d" n bus/max-batch) {:count n})))
    (let [pkt (byte-array 64)]
      (aset pkt 0 (unchecked-byte (bit-or (bit-shift-left (.get Cmd/CYCLED_WRITE) 6) (* 4 n))))
      (doseq [[i [addr v cyc]] (map-indexed vector writes)
              :let [o (+ 1 (* 4 i))]]
        (when-not (and (integer? addr) (<= 0 addr 0xFF)
                       (integer? v) (<= 0 v 0xFF)
                       (integer? cyc) (<= 0 cyc 0xFFFF))
          (throw (ex-info (format "bad write %s" (pr-str [addr v cyc])) {:write [addr v cyc]})))
        (aset pkt o       (unchecked-byte addr))
        (aset pkt (+ o 1) (unchecked-byte v))
        (aset pkt (+ o 2) (unchecked-byte (bit-shift-right cyc 8)))
        (aset pkt (+ o 3) (unchecked-byte cyc)))
      pkt)))

(defn clone-delay-packet
  "Build the 3 byte DELAY_CYCLES packet for `cycles` (0..65535) bus cycles."
  [cycles]
  (when-not (and (integer? cycles) (<= 0 cycles 0xFFFF))
    (throw (ex-info (format "bad delay %s" (pr-str cycles)) {:cycles cycles})))
  (byte-array [(unchecked-byte (bit-or (bit-shift-left (.get Cmd/COMMAND) 6) (.get Cmd/DELAY_CYCLES)))
               (unchecked-byte (bit-shift-right cycles 8))
               (unchecked-byte cycles)]))

(defn clone-io
  "Return an `io` map of `usbsid.sid.bus/run-plan!` for the open board.
  Writes and delays are sent at once, one packet per call: `:flush!` has
  nothing to do. A read waits for its reply at most 1.5 s and returns nil on
  timeout or failure: after a timeout every later read of this map returns
  nil without touching the board. A read with cycles sends a DELAY_CYCLES
  packet first. Create one map per plan."
  []
  (let [dead? (atom false)
        send! (fn [packet]
                (when-not (connected?)
                  (throw (ex-info "board not connected" {})))
                (jv-async-write packet))]
    {:write-batch! (fn [writes] (send! (clone-write-packet writes)))
     :delay!       (fn [cycles] (send! (clone-delay-packet cycles)))
     :flush!       (fn [] nil)
     :sleep-ms!    (fn [ms] (sleep-ms ms))
     :read!        (fn [addr cyc]
                     (when-not @dead?
                       (when (pos? (or cyc 0))
                         (send! (clone-delay-packet cyc)))
                       (let [f (future (try (jv-read addr) (catch Throwable _ -1)))
                             v (deref f read-timeout-ms ::timeout)]
                         (cond
                           (= ::timeout v) (do (reset! dead? true) (future-cancel f) nil)
                           (and (integer? v) (<= 0 v 0xFF)) (long v)
                           :else nil))))}))

(def ^:private gate-texts
  {:no-board       "No board connected"
   :bad-args       "Socket and SID must be 1 or 2"
   :bad-plan       "The plan is malformed"
   :no-clone-fw    "The firmware has no clone chip commands"
   :no-caps        "The board sent no clone capabilities"
   :caps-status    "The board refused the capability request"
   :not-sid-ok     "The chip does not support this SID"
   :chip-mismatch  "The board reports another chip than requested"
   :no-ack-reply   "The board did not report its config acknowledge state"})

(defn- gate-refusal
  [reason & {:as extra}]
  (merge {:ok false :error reason :stage :gate :reads [] :by-tag {}
          :message (or (get gate-texts reason) (bus/reason->text reason))}
         extra))

(defn- board-gate
  "Run all checks that need the board. Return a refusal map, or nil when the
  chip may be accessed."
  [chip socket sid]
  (if-not (clone-available?)
    (gate-refusal :no-clone-fw)
    (let [caps (clone-caps socket sid)]
      (cond
        (nil? caps)
        (gate-refusal :no-caps)

        (not (:ok caps))
        (gate-refusal :caps-status :status (:status caps)
                      :message (clone-status->text (:status caps)))

        (not (contains? (:flags caps) :sid-ok))
        (gate-refusal :not-sid-ok)

        (not= chip (:chip caps))
        (gate-refusal :chip-mismatch)

        :else
        (let [ack (config-acknowledged?)]
          (cond
            (nil? ack)   (gate-refusal :no-ack-reply)
            (false? ack) (gate-refusal :config-unacknowledged)))))))

(defn- clone-plan-session
  [chip socket sid plan opts]
  (let [config     (or (:config opts) (:config @state/*state))
        socket-key (get {1 :socket-one 2 :socket-two} socket)
        sid-key    (get {1 :sid1 2 :sid2} sid)
        refusal    (cond
                     (not (and socket-key sid-key))   (gate-refusal :bad-args)
                     (bus/busy?)                      (gate-refusal :busy)
                     (bus/validate-plan plan)         (gate-refusal :bad-plan
                                                                    :message (bus/validate-plan plan))
                     (not= chip (get-in config [socket-key :chiptype]))
                     (gate-refusal :chip-mismatch)
                     :else
                     (let [g (bus/can-run? (bus/gate-input config socket-key sid))]
                       (when-not (:ok g)
                         (gate-refusal (:reason g)))))
        refusal    (or refusal (board-gate chip socket sid))]
    (if refusal
      (do (state/log! (str "Clone plan refused: " (:message refusal)))
          refusal)
      (let [base   (get opts :base (get-in config [socket-key sid-key :addr]))
            _      (state/log! (if-let [label (:label plan)]
                                 (format "Socket %d: %s" socket label)
                                 (format "Running clone plan on socket %d SID %d (%s)"
                                         socket sid (name chip))))
            result (bus/try-run-plan! (clone-io) plan
                                      (assoc (select-keys opts [:ms-margin]) :base base))]
        (state/log! (if (:ok result)
                      "Clone plan done"
                      (str "Clone plan failed: " (or (:error result) "unknown error"))))
        result))))

(defn run-clone-plan!
  "Run bus plan `plan` (see `usbsid.sid.bus`) on the chip `chip` (key) of SID
  `sid` in socket `socket`. Refuse before any bus access when: no board is
  open, a plan is malformed or a session runs, stored config fails `bus/can-run?`,
  firmware lacks clone commands, board capabilities are missing, not OK,
  without a SID_OK flag or of another chip, or the config awaits an
  acknowledge. Opts: `:base` chip base address (default: SID address of
  the stored config), `:ms-margin`, `:config` (default: current state config).
  Return a future of the `bus/run-plan!` result. A refusal has `:stage :gate`,
  `:error` (keyword) and `:message`, and a busy bus gives `:error :busy`."
  ([chip socket sid plan] (run-clone-plan! chip socket sid plan {}))
  ([chip socket sid plan opts]
   (with-board "Clone plan" (gate-refusal :no-board)
     (fn []
       (try
         (clone-plan-session chip socket sid plan opts)
         (catch Throwable t
           (logging/severe "Clone plan error" t)
           (state/log! (str "Clone plan error: " (.getMessage t)))
           {:ok false :error (or (.getMessage t) (str t)) :stage :driver
            :reads [] :by-tag {}}))))))

(defn play-tone!
  "Play a tone of `waveform` for a second on the SID at bus base `base`, then
  silence it. Return a future of a map `{:ok bool :message text}`, never throws.
  The EXIT block of the plan silences the SID after any failure."
  [base waveform]
  (with-board "Play tone" {:ok false :message "No board connected"}
    (fn []
      (try
        (let [clock  (:clock-rate (board-config @state/*state))
              plan   (tone/tone-plan waveform clock)
              _      (state/log! (format "Playing %s tone on SID at $%02X" (name waveform) base))
              result (bus/try-run-plan! (clone-io) plan {:base base})
              err    (:error result)]
          (state/log! (if (:ok result) "Tone done" (str "Tone failed: " (or err "unknown error"))))
          (if (:ok result)
            {:ok true :message "Done"}
            {:ok      false
             :message (cond (keyword? err) (bus/reason->text err)
                            (seq err)      err
                            :else          "Tone failed")}))
        (catch Throwable t
          (logging/severe "Play tone error" t)
          {:ok false :message (str "Tone error: " (.getName (class t)))})))))
