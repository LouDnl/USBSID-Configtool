;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; driver_test.clj (Configtool tests)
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

(ns usbsid.driver-test
  (:require
   [clojure.test        :refer [deftest is testing]]
   [usbsid.driver       :as driver]
   [usbsid.config-model :as model]
   [usbsid.state]))

; Test helpers

(defn- make-buf
  "64-byte zero array with specific [offset value] pairs set.
  Values are treated as unsigned bytes (0-255)."
  [& pairs]
  (let [buf (byte-array 64)]
    (doseq [[i v] (partition 2 pairs)]
      (aset buf (int i) (unchecked-byte (int v))))
    buf))

; PAL clock:     985248 = 0x0F08A0 → bytes 0x0F 0x08 0xA0
(def pal-bytes     [7 0x0F  8 0x08  9 0xA0])
; NTSC clock:   1022727 = 0x0F9B07 → bytes 0x0F 0x9B 0x07
(def ntsc-bytes    [7 0x0F  8 0x9B  9 0x07])
; DEFAULT clock: 1000000 = 0x0F4240 → bytes 0x0F 0x42 0x40
(def default-bytes [7 0x0F  8 0x42  9 0x40])

; parse-config-bytes tests

(deftest parse-clock-rate
  (testing "PAL clock"
    (let [cfg (driver/parse-config-bytes (apply make-buf pal-bytes))]
      (is (= :pal (:clock-rate cfg)))))
  (testing "NTSC clock"
    (let [cfg (driver/parse-config-bytes (apply make-buf ntsc-bytes))]
      (is (= :ntsc (:clock-rate cfg)))))
  (testing "DEFAULT clock"
    (let [cfg (driver/parse-config-bytes (apply make-buf default-bytes))]
      (is (= :default (:clock-rate cfg))))))

(deftest parse-booleans
  (let [buf (apply make-buf
              (concat pal-bytes
                [2 1    ; need_confirmation
                 3 1    ; disable_changedetect
                 5 1    ; lock_clockrate
                 6 1    ; external_clock
                 57 1   ; stereo_en
                 58 1   ; lock_audio_sw
                 48 1   ; inband
                 59 1   ; rx_ring
                 60 7])) ; mirrored|flipped|mixed all set
        cfg (driver/parse-config-bytes buf)]
    (is (true?  (:need-confirmation cfg)))
    (is (true?  (:socket_change_detect cfg)))
    (is (true?  (:lock-clockrate cfg)))
    (is (true?  (:external-clock cfg)))
    (is (true?  (:rx-ring cfg)))
    (is (true?  (:inband cfg)))
    (is (true?  (:stereo-en cfg)))
    (is (true?  (:lock-audio-sw cfg)))
    (is (true?  (:mirrored cfg)))
    (is (true?  (:flipped cfg)))
    (is (true?  (:mixed cfg)))))

(deftest parse-booleans-false
  (let [cfg (driver/parse-config-bytes (byte-array 64))]
    (is (false? (:need-confirmation cfg)))
    (is (false? (:socket_change_detect cfg)))
    (is (false? (:lock-clockrate cfg)))
    (is (false? (:external-clock cfg)))
    (is (false? (:inband cfg)))
    (is (false? (:stereo-en cfg)))
    (is (false? (:lock-audio-sw cfg)))
    (is (false? (:mirrored cfg)))
    (is (false? (:flipped cfg)))
    (is (false? (:mixed cfg)))))

(deftest parse-mirrored-bits
  (testing "mirrored only (bit 0)"
    (let [cfg (driver/parse-config-bytes (make-buf 60 1))]
      (is (true?  (:mirrored cfg)))
      (is (false? (:flipped cfg)))
      (is (false? (:mixed cfg)))))
  (testing "flipped only (bit 1)"
    (let [cfg (driver/parse-config-bytes (make-buf 60 2))]
      (is (false? (:mirrored cfg)))
      (is (true?  (:flipped cfg)))
      (is (false? (:mixed cfg)))))
  (testing "mixed only (bit 2)"
    (let [cfg (driver/parse-config-bytes (make-buf 60 4))]
      (is (false? (:mirrored cfg)))
      (is (false? (:flipped cfg)))
      (is (true?  (:mixed cfg))))))

(deftest parse-socket-one
  (let [buf (apply make-buf
              (concat pal-bytes
                [10 1      ; enabled
                 11 1      ; dualsid
                 12 2      ; chiptype = SKPICO
                 13 0x10   ; sid1.id=0 (lo nibble), sid2.id=1 (hi nibble)
                 14 2      ; sid1.type = MOS8580
                 15 3]))   ; sid2.type = MOS6581
        cfg (driver/parse-config-bytes buf)]
    (is (true?    (get-in cfg [:socket-one :enabled])))
    (is (true?    (get-in cfg [:socket-one :dualsid])))
    (is (= :skpico (get-in cfg [:socket-one :chiptype])))
    (is (= 0      (get-in cfg [:socket-one :sid1 :id])))
    (is (= 0x00   (get-in cfg [:socket-one :sid1 :addr])))
    (is (= :mos8580 (get-in cfg [:socket-one :sid1 :type])))
    (is (= 1      (get-in cfg [:socket-one :sid2 :id])))
    (is (= 0x20   (get-in cfg [:socket-one :sid2 :addr])))
    (is (= :mos6581 (get-in cfg [:socket-one :sid2 :type])))))

(deftest parse-socket-two
  (let [buf (apply make-buf
              (concat pal-bytes
                [20 1      ; enabled
                 21 0      ; dualsid=false
                 23 3      ; chiptype = ARMSID
                 24 0x21   ; sid1.id=1 (lo nibble), sid2.id=2 (hi nibble)
                 25 3      ; sid1.type = MOS6581
                 26 0]))   ; sid2.type = UNKNOWN
        cfg (driver/parse-config-bytes buf)]
    (is (true?     (get-in cfg [:socket-two :enabled])))
    (is (false?    (get-in cfg [:socket-two :dualsid])))
    (is (= :armsid (get-in cfg [:socket-two :chiptype])))
    (is (= 1       (get-in cfg [:socket-two :sid1 :id])))
    (is (= 0x20    (get-in cfg [:socket-two :sid1 :addr])))
    (is (= :mos6581 (get-in cfg [:socket-two :sid1 :type])))
    (is (= 2       (get-in cfg [:socket-two :sid2 :id])))
    (is (= 0x40    (get-in cfg [:socket-two :sid2 :addr])))))

(deftest parse-led
  (let [buf  (make-buf 30 1  31 1)
        cfg  (driver/parse-config-bytes buf)
        buf2 (make-buf 30 0  31 0)
        cfg2 (driver/parse-config-bytes buf2)]
    (is (true?  (get-in cfg  [:led :enabled])))
    (is (true?  (get-in cfg  [:led :idle-breathe])))
    (is (false? (get-in cfg2 [:led :enabled])))
    (is (false? (get-in cfg2 [:led :idle-breathe])))))

(deftest parse-rgbled
  (let [buf (make-buf 40 1  41 0  42 200  43 3)
        cfg (driver/parse-config-bytes buf)]
    (is (true?  (get-in cfg [:rgbled :enabled])))
    (is (false? (get-in cfg [:rgbled :idle-breathe])))
    (is (= 200  (get-in cfg [:rgbled :brightness])))
    (is (= 3    (get-in cfg [:rgbled :sid-to-use])))))

(deftest parse-rgbled-sid-to-use-zero
  (testing "sid-to-use=0 in buf → -1 (off)"
    (let [cfg (driver/parse-config-bytes (make-buf 40 1  43 0))]
      (is (= -1 (get-in cfg [:rgbled :sid-to-use]))))))

(deftest parse-features
  (let [buf (make-buf 51 1  52 1  53 1  54 1  55 1  56 2)
        cfg (driver/parse-config-bytes buf)]
    (is (true? (get-in cfg [:cdc    :enabled])))
    (is (true? (get-in cfg [:webusb :enabled])))
    (is (true? (get-in cfg [:asid   :enabled])))
    (is (true? (get-in cfg [:midi   :enabled])))
    (is (true? (get-in cfg [:fmopl  :enabled])))
    (is (= 2   (get-in cfg [:fmopl  :sidno])))))

; config->commands tests

(deftest commands-count
  (testing "always emits 30 SET_CONFIG commands"
    (is (= 30 (count (driver/config->commands model/initial-config))))))

(deftest commands-clock-pal
  (let [cfg   (assoc model/initial-config :clock-rate :pal :lock-clockrate false)
        cmds  (driver/config->commands cfg)
        [s i v] (first cmds)]
    (is (= 0x0 s))
    (is (= 1   i))   ; PAL id = 1
    (is (= 0   v)))) ; lock = false

(deftest commands-clock-ntsc-locked
  (let [cfg   (assoc model/initial-config :clock-rate :ntsc :lock-clockrate true)
        [s i v] (first (driver/config->commands cfg))]
    (is (= 0x0 s))
    (is (= 2   i))   ; NTSC id = 2
    (is (= 1   v)))) ; lock = true

(defn- clock-triple
  "First SET_CONFIG triple built by single-config-item for path/value."
  [current path value]
  (first (driver/config->commands
          (driver/single-config-item current path value))))

(deftest single-item-lock-keeps-clock-rate
  (is (= [0x0 2 1] (clock-triple {:clock-rate :ntsc :lock-clockrate false}
                                 [:lock-clockrate] true))))

(deftest single-item-rate-keeps-lock
  (is (= [0x0 2 1] (clock-triple {:clock-rate :pal :lock-clockrate true}
                                 [:clock-rate] :ntsc))))

(deftest single-item-clock-missing-state-uses-defaults
  (is (= [0x0 2 0] (clock-triple {} [:clock-rate] :ntsc))))

(deftest commands-socket-one-enabled
  (let [cfg  (assoc-in model/initial-config [:socket-one :enabled] true)
        cmds (driver/config->commands cfg)
        s1-enabled (second cmds)] ; index 1 = [0x1 0x0 enabled]
    (is (= [0x1 0x0 1] s1-enabled))))

(deftest commands-socket-one-disabled
  (let [cfg  (assoc-in model/initial-config [:socket-one :enabled] false)
        cmds (driver/config->commands cfg)
        s1-enabled (second cmds)]
    (is (= [0x1 0x0 0] s1-enabled))))

(deftest commands-socket-one-chiptype
  (let [cfg  (assoc-in model/initial-config [:socket-one :chiptype] :armsid)
        cmds (driver/config->commands cfg)
        s1-chip (nth cmds 3)] ; index 3 = [0x1 0x2 chiptype-id]
    (is (= [0x1 0x2 3] s1-chip)))) ; ARMSID id = 3

(deftest commands-socket-one-sid-types
  (let [cfg  (-> model/initial-config
                 (assoc-in [:socket-one :sid1 :type] :mos8580)
                 (assoc-in [:socket-one :sid2 :type] :mos6581))
        cmds (driver/config->commands cfg)]
    (is (= [0x1 0x4 2] (nth cmds 4))) ; sid1.type = MOS8580 id=2
    (is (= [0x1 0x5 3] (nth cmds 5))))) ; sid2.type = MOS6581 id=3

(deftest commands-led
  (let [cfg  (assoc model/initial-config :led {:enabled false :idle-breathe true})
        cmds (driver/config->commands cfg)]
    (is (= [0x3 0x0 0] (nth cmds 11))) ; LED enabled=false
    (is (= [0x3 0x1 1] (nth cmds 12))))) ; LED idle-breathe=true

(deftest commands-rgbled-brightness
  (let [cfg  (assoc model/initial-config :rgbled {:enabled true :idle-breathe false
                                                   :brightness 255 :sid-to-use 2})
        cmds (driver/config->commands cfg)]
    (is (= [0x4 0x0 1]   (nth cmds 13))) ; RGB enabled
    (is (= [0x4 0x1 0]   (nth cmds 14))) ; idle-breathe=false
    (is (= [0x4 0x2 255] (nth cmds 15))) ; brightness
    (is (= [0x4 0x3 2]   (nth cmds 16))))) ; sid-to-use=2

(deftest commands-rgbled-sid-negative
  (testing "sid-to-use=-1 → max(0,-1)=0 in command"
    (let [cfg  (assoc model/initial-config :rgbled {:enabled false :idle-breathe false
                                                     :brightness 0 :sid-to-use -1})
          cmds (driver/config->commands cfg)]
      (is (= [0x4 0x3 0] (nth cmds 16))))))

(deftest commands-fmopl
  (let [cfg  (assoc model/initial-config :fmopl {:enabled true :sidno 2})
        cmds (driver/config->commands cfg)]
    (is (= [0x9 1 2] (nth cmds 19))) ; FMOpl enabled=1, buffer[3] = sidno
    (is (= [0x9 0 0] (nth (driver/config->commands
                           (assoc model/initial-config :fmopl {:enabled false :sidno 2})) 19)))
    (is (= [0x9 1 0] (nth (driver/config->commands
                           (assoc model/initial-config :fmopl {:enabled true :sidno 0})) 19)))
    (is (= 19 (get driver/config-path->command-id [:fmopl :sidno])))))

(deftest fmopl-write-plan-decisions
  (let [plan (fn [cur path v] (driver/fmopl-write-plan {:fmopl cur} path v))]
    (testing "enable with sidno 0 or nil is refused with a warning"
      (doseq [cur [{:enabled false :sidno 0} {:enabled false} nil]]
        (let [p (plan cur [:fmopl :enabled] true)]
          (is (false? (:send? p)))
          (is (false? (:reread? p)))
          (is (= "FMOpl needs a SID number 1-4" (:warn p))))))
    (testing "enable with sidno 1-4 sends and re-reads"
      (doseq [n [1 2 3 4]]
        (is (= {:send? true :reread? true :warn nil}
               (plan {:enabled false :sidno n} [:fmopl :enabled] true)))))
    (testing "disable always sends"
      (is (true? (:send? (plan {:enabled true :sidno 0} [:fmopl :enabled] false))))
      (is (true? (:reread? (plan {:enabled true :sidno 2} [:fmopl :enabled] false)))))
    (testing "sidno change while enabled"
      (is (true? (:send? (plan {:enabled true :sidno 2} [:fmopl :sidno] 3))))
      (is (false? (:send? (plan {:enabled true :sidno 2} [:fmopl :sidno] 0)))))
    (testing "non-fmopl path is unaffected"
      (is (= {:send? true :reread? false :warn nil}
             (driver/fmopl-write-plan {} [:rx-ring] true))))))

(deftest parse-clock-link-bit
  (testing "byte 6 bit 0 = external-clock (read-only), bit 1 = clock-link"
    (doseq [[b ext link] [[0 false false] [1 true false] [2 false true] [3 true true]]]
      (let [buf (byte-array 64)]
        (aset-byte buf 6 b)
        (let [cfg (driver/parse-config-bytes buf)]
          (is (= ext  (:external-clock cfg)))
          (is (= link (:clock-link cfg))))))))

(deftest link-clock-command-byte
  (is (= 0x84 driver/link-clock-cmd))
  (is (not (contains? driver/config-path->command-id [:external-clock]))))

(deftest commands-advanced
  (let [cfg  (assoc model/initial-config
                    :stereo-en true :lock-audio-sw false
                    :mirrored false :flipped true :mixed false)
        cmds (driver/config->commands cfg)]
    (is (= [0xA 1 0] (nth cmds 20))) ; stereo_en
    (is (= [0xB 0 0] (nth cmds 21))) ; lock_audio_sw
    (is (= [0xC 0 0] (nth cmds 22))) ; mirrored
    (is (= [0xD 1 0] (nth cmds 23))) ; flipped
    (is (= [0xE 0 0] (nth cmds 24))))) ; mixed

(deftest commands-rx-ring
  (testing "rx-ring emits BOARD_RXRING (item 17) at index 27"
    (is (= [0x11 1 0] (nth (driver/config->commands model/initial-config) 27)))
    (is (= [0x11 0 0] (nth (driver/config->commands
                            (assoc model/initial-config :rx-ring false)) 27)))))

(deftest commands-inband
  (testing "inband emits BOARD_INBAND (item 20) as last command"
    (is (= 29 (get driver/config-path->command-id [:inband])))
    (is (= [0x14 0 0] (nth (driver/config->commands model/initial-config) 29)))
    (is (= [0x14 1 0] (nth (driver/config->commands
                            (assoc model/initial-config :inband true)) 29)))))

(deftest filter-supported-commands-inband
  (let [cmds  (driver/config->commands model/initial-config)
        kept? (fn [fw] (boolean (some #(= 0x14 (first %))
                                      (driver/filter-supported-commands fw cmds))))]
    (testing "firmware older than 0.9.1 drops item 0x14"
      (is (not (kept? "0.9.0")))
      (is (not (kept? nil))))
    (testing "firmware 0.9.1 and newer keeps item 0x14"
      (is (kept? "0.9.1"))
      (is (kept? "1.0.0")))))

(deftest filter-supported-commands-rx-ring
  (let [cmds (driver/config->commands model/initial-config)]
    (testing "command list count is 30"
      (is (= 30 (count cmds))))
    (testing "old firmware drops items 0x11, 0x13 and 0x14"
      (is (= 27 (count (driver/filter-supported-commands "0.8.1" cmds))))
      (is (not-any? #(= 0x11 (first %)) (driver/filter-supported-commands nil cmds))))
    (testing "0.9.0 keeps item 0x11, drops items 0x13 and 0x14"
      (is (= (vec (drop-last 2 cmds))
             (driver/filter-supported-commands "0.9.0-20261108" cmds))))))

(deftest parse-rx-ring-bit
  (testing "byte 59 = rx-ring, byte 6 bit 0 = external-clock, byte 6 bits 1-2 do not set rx-ring"
    (let [buf (byte-array 64)]
      (aset-byte buf 59 1)
      (let [cfg (driver/parse-config-bytes buf)]
        (is (true?  (:rx-ring cfg)))
        (is (false? (:external-clock cfg))))
      (aset-byte buf 59 0)
      (aset-byte buf 6 4)
      (let [cfg (driver/parse-config-bytes buf)]
        (is (false? (:rx-ring cfg)))
        (is (false? (:external-clock cfg))))
      (aset-byte buf 6 3)
      (let [cfg (driver/parse-config-bytes buf)]
        (is (false? (:rx-ring cfg)))
        (is (true?  (:external-clock cfg)))))))

(deftest commands-sections-match-c-tool
  (testing "section indices match cfg_usbsid.c write_config"
    (let [cmds (into {} (map (fn [[s i _]] [[s i] true]) (driver/config->commands model/initial-config)))]
      ; From write_config in cfg_usbsid.c
      (is (get cmds [0x0 1]))  ; clock_rate / lock combo - id varies
      (is (get cmds [0x1 0x0])) ; socketOne.enabled
      (is (get cmds [0x1 0x1])) ; socketOne.dualsid
      (is (get cmds [0x1 0x2])) ; socketOne.chiptype
      (is (get cmds [0x1 0x4])) ; socketOne.sid1.type
      (is (get cmds [0x1 0x5])) ; socketOne.sid2.type
      (is (get cmds [0x2 0x0])) ; socketTwo.enabled
      (is (get cmds [0x3 0x0])) ; LED.enabled
      (is (get cmds [0x4 0x0])) ; RGBLED.enabled
      (is (get cmds [0x9 0]))   ; FMOpl
      (is (get cmds [0xC 0]))   ; mirrored
      (is (get cmds [0xD 0]))   ; flipped
      (is (get cmds [0xE 0])))))  ; mixed

; legacy (v0.5/v0.6) parse tests
; Layout sourced from firmware config.c at commits d155709d / 5ad6a671 / 1abe6c2d.

(deftest parse-legacy-clonetype-byte-13
  (testing "legacy byte 13 = clonetype (NOT sid-id nibbles)"
    ; chiptype=1 (clone), clonetype=2 (SKPico) → :skpico
    (let [buf (apply make-buf
                     (concat pal-bytes [10 1  11 1  12 1  13 2  14 2  15 3]))
          cfg (driver/parse-config-bytes :legacy buf)]
      (is (= :skpico  (get-in cfg [:socket-one :chiptype])))
      ; sid ids are implicit on legacy: 0 / 1 for socket 1
      (is (= 0        (get-in cfg [:socket-one :sid1 :id])))
      (is (= 1        (get-in cfg [:socket-one :sid2 :id])))
      (is (= :mos8580 (get-in cfg [:socket-one :sid1 :type])))
      (is (= :mos6581 (get-in cfg [:socket-one :sid2 :type]))))))

(deftest parse-legacy-chiptype-combinations
  (testing "chiptype=0 (real) → :real regardless of clonetype byte"
    (let [cfg (driver/parse-config-bytes :legacy (make-buf 12 0 13 5))]
      (is (= :real (get-in cfg [:socket-one :chiptype])))))
  (testing "chiptype=2 (unknown) → :unknown"
    (let [cfg (driver/parse-config-bytes :legacy (make-buf 12 2 13 0))]
      (is (= :unknown (get-in cfg [:socket-one :chiptype])))))
  (testing "clone + ARMSID/FPGASID/RedipSID map correctly"
    (is (= :armsid   (get-in (driver/parse-config-bytes :legacy (make-buf 12 1 13 3)) [:socket-one :chiptype])))
    (is (= :fpgasid  (get-in (driver/parse-config-bytes :legacy (make-buf 12 1 13 4)) [:socket-one :chiptype])))
    (is (= :redipsid (get-in (driver/parse-config-bytes :legacy (make-buf 12 1 13 5)) [:socket-one :chiptype])))))

(deftest parse-legacy-mirrored-byte-22
  (testing "legacy byte 22 holds the global mirrored flag (NOT byte 60)"
    (let [cfg (driver/parse-config-bytes :legacy (make-buf 22 1))]
      (is (true?  (:mirrored cfg)))
      (is (false? (:flipped cfg)))
      (is (false? (:mixed cfg)))))
  (testing "legacy byte 60 is ignored (v0.7 bitfield doesn't exist)"
    (let [cfg (driver/parse-config-bytes :legacy (make-buf 60 7))]
      (is (false? (:mirrored cfg)))
      (is (false? (:flipped cfg)))
      (is (false? (:mixed cfg))))))

(deftest parse-legacy-no-confirm-flow
  (testing "legacy parser hard-sets :need-confirmation / :socket_change_detect false"
    (let [cfg (driver/parse-config-bytes :legacy (make-buf 2 1 3 1))]
      (is (false? (:need-confirmation cfg)))
      (is (false? (:socket_change_detect cfg))))))

; legacy write tests

(deftest commands-legacy-mirrored-route
  (testing "legacy writer routes :mirrored to [0x2 0x6 v], NOT [0xC v 0]"
    (let [cfg  (assoc model/initial-config :mirrored true)
          cmds (set (driver/config->commands :legacy cfg))]
      (is (contains? cmds [0x2 0x6 1]))
      (is (not-any? (fn [[s _ _]] (= s 0xC)) cmds)))))

(deftest commands-legacy-no-flip-mix
  (testing "legacy writer omits sections 0xD (flipped) and 0xE (mixed)"
    (let [cfg  (assoc model/initial-config :flipped true :mixed true)
          cmds (driver/config->commands :legacy cfg)]
      (is (not-any? (fn [[s _ _]] (#{0xD 0xE} s)) cmds)))))

(deftest commands-legacy-split-chiptype-clonetype
  (testing "legacy writer emits chiptype + clonetype for clone chips"
    (let [cfg  (-> model/initial-config
                   (assoc-in [:socket-one :chiptype] :armsid)
                   (assoc-in [:socket-two :chiptype] :real))
          cmds (set (driver/config->commands :legacy cfg))]
      ; ARMSID → chiptype=1 (clone), clonetype=3
      (is (contains? cmds [0x1 0x2 1]))
      (is (contains? cmds [0x1 0x3 3]))
      ; Real → chiptype=0, clonetype=0
      (is (contains? cmds [0x2 0x2 0]))
      (is (contains? cmds [0x2 0x3 0])))))

(deftest commands-legacy-drops-unsupported-chip
  (testing "legacy writer drops chiptype + clonetype writes for v0.7-only chips"
    (let [cfg  (assoc-in model/initial-config [:socket-one :chiptype] :arm2sid)
          cmds (driver/config->commands :legacy cfg)
          s1   (filter (fn [[s _ _]] (= s 0x1)) cmds)]
      ; :arm2sid has no legacy mapping → no chiptype (0x2) or clonetype (0x3) write
      (is (not-any? (fn [[_ i _]] (#{0x2 0x3} i)) s1))
      ; enabled / dualsid / sid types must still be present
      (is (some (fn [[_ i _]] (= i 0x0)) s1))
      (is (some (fn [[_ i _]] (= i 0x1)) s1))
      (is (some (fn [[_ i _]] (= i 0x4)) s1))
      (is (some (fn [[_ i _]] (= i 0x5)) s1)))))

; Reset SID registers command (RESET_SID 0x0E, arg 1, same as cfg_usbsid --reset-sid-registers)

(deftest reset-sid-registers-wired
  (testing "driver fn is defined"
    (is (fn? driver/reset-sid-registers!)))
  (testing "GUI event dispatches to a handler"
    (require 'usbsid.events)
    (is (contains? (methods @(resolve 'usbsid.events/handle)) :reset-sid-registers))))

(deftest features-read-gate
  (testing "no read below 0.8.0, nil without touching the driver"
    (is (nil? (#'driver/do-read-features "0.7.7")))
    (is (nil? (#'driver/do-read-features nil)))
    (is (nil? (#'driver/do-read-features "garbage"))))
  (testing "features command id is US_FEATURES"
    (is (= 0x82 driver/features-cmd))))

(deftest config-change-ordering
  (require 'usbsid.events)
  (let [plan (resolve 'usbsid.events/config-change-plan)
        conn {:status :connected :fw-line :v0_7}]
    (testing "state update comes before the board write"
      (is (= [[:state [:fmopl :enabled] true] [:driver [:fmopl :enabled] true]]
             (plan conn [:fmopl :enabled] true))))
    (testing "no board write when not connected, unknown or legacy"
      (is (= [[:state [:a] 1]] (plan {:status :disconnected :fw-line :v0_7} [:a] 1)))
      (is (= [[:state [:a] 1]] (plan {:status :connected :fw-line :unknown} [:a] 1)))
      (is (= [[:state [:a] 1]] (plan {:status :connected :fw-line :legacy} [:a] 1))))
    (testing "last-preset never reaches the board"
      (is (= [[:state [:last-preset] 2]] (plan conn [:last-preset] 2))))))

(deftest config-read-gate
  (is (true? (driver/config-read-ready? "0.7.0")))
  (is (true? (driver/config-read-ready? "0.5.1")))
  (is (false? (driver/config-read-ready? nil)))
  (is (false? (driver/config-read-ready? "0.0.0-ERROR")))
  (is (false? (driver/config-read-ready? "garbage"))))

; MIDI emulator app (byte 49, BOARD_EMUAPP item 0x13)

(deftest parse-midi-emulator-app
  (testing "byte 49 = [:midi :emulator-app], default 0"
    (let [buf (byte-array 64)]
      (is (= 0 (get-in (driver/parse-config-bytes buf) [:midi :emulator-app])))
      (aset-byte buf 49 1)
      (is (= 1 (get-in (driver/parse-config-bytes buf) [:midi :emulator-app])))
      (is (false? (get-in (driver/parse-config-bytes buf) [:midi :enabled])))))
  (testing "initial-config default is Cynthcart"
    (is (= 0 (get-in model/initial-config [:midi :emulator-app])))))

(deftest commands-emulator-app
  (testing "command index 28 is BOARD_EMUAPP [0x13 app 0]"
    (is (= 28 (get driver/config-path->command-id [:midi :emulator-app])))
    (is (= [0x13 0 0] (nth (driver/config->commands model/initial-config) 28)))
    (is (= [0x13 1 0] (nth (driver/config->commands
                            (assoc-in model/initial-config [:midi :emulator-app] 1)) 28)))
    (is (= [0x13 1 0] (nth (driver/config->commands
                            (driver/single-config-item {} [:midi :emulator-app] 1)) 28)))))

(deftest filter-supported-commands-emulator-app
  (let [cmds (driver/config->commands model/initial-config)
        has? (fn [r] (boolean (some #(= 0x13 (first %)) r)))]
    (testing "fresh firmware with emulator bit keeps item 0x13"
      (is (has? (driver/filter-supported-commands "0.9.1" 0x80 cmds)))
      (is (= cmds (driver/filter-supported-commands "0.9.1" 0xFF cmds))))
    (testing "fw 0.9.0 and older drop item 0x13 (suffix after patch is ignored)"
      (is (not (has? (driver/filter-supported-commands "0.9.0" 0x80 cmds))))
      (is (not (has? (driver/filter-supported-commands "0.8.1" 0x80 cmds)))))
    (testing "no emulator bit or no features byte drops item 0x13"
      (is (not (has? (driver/filter-supported-commands "0.9.1" 0x7F cmds))))
      (is (not (has? (driver/filter-supported-commands "0.9.1" nil cmds)))))))

(deftest midi-commands-gating
  (let [orig @usbsid.state/*state
        run  (fn [conn f & {:keys [open?] :or {open? true}}]
               (swap! usbsid.state/*state assoc :connection conn :log [])
               (let [r (with-redefs [driver/connected? (fn [] open?)] @(f))]
                 [r (last (:log @usbsid.state/*state))]))
        midi [[driver/midi-load-state! "Load MIDI state"]
              [driver/midi-save-state! "Save MIDI state"]
              [driver/midi-reset-state! "Reset MIDI state"]
              [driver/c64-midiapp-start! "Start C64 MIDI app"]
              [driver/c64-midiapp-stop! "Stop C64 MIDI app"]
              [driver/c64-midiapp-restart! "Restart C64 MIDI app"]]]
    (try
      (testing "unsupported board refuses without touching the driver"
        (doseq [f [driver/midi-load-state! driver/midi-save-state! driver/midi-reset-state!]]
          (let [[r l] (run {:fw-version "0.7.0" :features 0} f)]
            (is (false? r))
            (is (re-find #"not supported" l))))
        (doseq [f [driver/c64-midiapp-start! driver/c64-midiapp-stop! driver/c64-midiapp-restart!]]
          (let [[r l] (run {:fw-version "0.9.1" :features 0x00} f)]
            (is (false? r))
            (is (re-find #"not supported" l)))))
      (testing "no open board refuses before capability gating"
        (doseq [[f label] midi
                conn [{:fw-version "0.9.1" :features 0xFF}
                      {:fw-version "0.7.0" :features 0}]]
          (let [[r l] (run conn f :open? false)]
            (is (false? r))
            (is (= (str label " refused: no board connected") l)))))
      (testing "ids of start/stop/restart follow the protocol header"
        (is (= [0x6D 0x6E 0x6F] [driver/start-c64-midiapp-cmd
                                 driver/stop-c64-midiapp-cmd
                                 driver/restart-c64-midiapp-cmd])))
      (finally (reset! usbsid.state/*state orig)))))

(deftest parse-midi-uart-byte
  (testing "byte 50: 0 = unsupported, bit 7 = enabled, bits 0-6 = GPIO"
    (doseq [[b sup en gpio] [[0x00 false false 0]
                             [0x11 true  false 17]
                             [0x91 true  true  17]
                             [0x8e true  true  14]]]
      (let [buf (byte-array 64)]
        (aset-byte buf 50 (unchecked-byte b))
        (let [u (:midi-uart (driver/parse-config-bytes buf))]
          (is (= sup  (:supported u)))
          (is (= en   (:enabled u)))
          (is (= gpio (:gpio u))))))))

(deftest midi-uart-command-bytes
  (is (= 0x63 driver/midi-uart-cmd))
  (testing "RESET_MIDI_STATE stays 0x62, never the MIDI UART byte"
    (is (= 0x62 (bit-and (.get usbsid.Config$Cfg/RESET_MIDI_STATE) 0xff)))))


(deftest driver-version-lookup
  (testing "build resource wins"
    (with-redefs [driver/jv-resource-version (constantly "1.3.3")
                  driver/jv-jar-name (constantly "usbsid-usb-driver-library-java-9.9.9.jar")]
      (is (= "1.3.3" (driver/driver-version)))))
  (testing "jar file name is the fallback"
    (with-redefs [driver/jv-resource-version (constantly nil)
                  driver/jv-jar-name (constantly "usbsid-usb-driver-library-java-1.3.3.jar")]
      (is (= "1.3.3" (driver/driver-version)))))
  (testing "no match gives unknown"
    (with-redefs [driver/jv-resource-version (constantly nil)
                  driver/jv-jar-name (constantly "classes")]
      (is (= "unknown" (driver/driver-version)))))
  (testing "throwing lookups give unknown"
    (with-redefs [driver/jv-resource-version #(throw (RuntimeException. "x"))
                  driver/jv-jar-name #(throw (RuntimeException. "y"))]
      (is (= "unknown" (driver/driver-version))))))
