;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; config_model.clj (Configtool)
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

(ns usbsid.config-model
  "USBSID-Pico config options"
  (:require
   [clojure.string :refer [join split]]))


;;; What you doing?

(defn deep-merge
  "Merge submap items with submap items"
  [a b]
  (if (and (map? a) (map? b))
    (merge-with deep-merge a b)
    b))

(defn parse-pcb-version
  "PCB version string to integer"
  [pcbver]
  (if (string? pcbver)
    (Long/parseLong (join "" (split pcbver #"\.")))
    999))

;;; MIDI UART in

(defn midi-uart-gpios
  "Valid MIDI UART in GPIOs for a PCB version string. Below v1.3 allow
   14 15 17 26 27 28, v1.3 allow 14 17 26 27 28, v1.4 and newer allow 17.
   An unknown version allows 17 only."
  [pcbver]
  (let [v (parse-pcb-version pcbver)]
    (cond
      (< v 13) [14 15 17 26 27 28]
      (= v 13) [14 17 26 27 28]
      :else    [17])))

(defn midi-uart-blocked?
  "True when clock link is on and MIDI UART in is set to GPIO 17, which the
   clock link uses. Enabling MIDI UART in is refused by the firmware then."
  [config]
  (boolean (and (:clock-link config)
                (= 17 (get-in config [:midi-uart :gpio])))))

(defn clock-link-blocked?
  "True when MIDI UART in is enabled on GPIO 17, which clock link needs."
  [config]
  (boolean (and (get-in config [:midi-uart :enabled])
                (= 17 (get-in config [:midi-uart :gpio])))))

(defn hotflip-ok?
  "True when both sockets are enabled with the same number of SIDs and not
   mirrored. A flip of other layouts leaves a SID without an address."
  [{:keys [socket-one socket-two mirrored]}]
  (boolean (and (:enabled socket-one)
                (:enabled socket-two)
                (= (boolean (:dualsid socket-one)) (boolean (:dualsid socket-two)))
                (not mirrored))))

;;; Firmware version and capabilities

(defn parse-fw-triple
  "Firmware version string to [major minor patch], nil when unparseable.
   Accept an optional leading v and any suffix after the patch number."
  [fwver]
  (when-let [[_ ma mi pa] (when (string? fwver)
                            (re-find #"^\s*[vV]?(\d+)\.(\d+)(?:\.(\d+))?" fwver))]
    [(Long/parseLong ma) (Long/parseLong mi) (if pa (Long/parseLong pa) 0)]))

(defn parse-fw-version
  "Firmware version string to a comparable integer, 0 when unparseable.
   Versions 0.1.0 to 0.9.9 keep the digit form (0.7.0 is 70, 0.8.1 is 81).
   Every other version maps to 100 plus major*10000 + minor*100 + patch:
   0.10.0 (1100) stays below 1.0.0 (10100) and above 0.9.9 (99)."
  [fwver]
  (if-let [[ma mi pa] (parse-fw-triple fwver)]
    (if (and (zero? ma) (<= mi 9) (<= pa 9))
      (+ (* mi 10) pa)
      (+ 100 (* ma 10000) (* mi 100) pa))
    0))

(defn fw-newer-than?
  "True when firmware version is strictly newer than the [major minor
   patch] floor. Unparseable input returns false."
  [fwver floor]
  (if-let [triple (parse-fw-triple fwver)]
    (pos? (compare triple (vec floor)))
    false))

(defn fw-at-least?
  "True when firmware version is equal to or newer than the [major minor
   patch] floor. Unparseable input returns false."
  [fwver floor]
  (if-let [triple (parse-fw-triple fwver)]
    (not (neg? (compare triple (vec floor))))
    false))

(defn rx-ring-version?
  "True when the firmware version string is newer than 0.8.1 (0.8.1 excluded).
   Unparseable input returns false."
  [fwver]
  (fw-newer-than? fwver [0 8 1]))

(defn inband-version?
  "True for firmware version 0.9.1 or newer, which knows in-band config mode.
   Unparseable input returns false."
  [fwver]
  (fw-at-least? fwver [0 9 1]))

(def unreleased-fw-floor
  "Last released firmware version. Capabilities of newer firmware gate on
   a version strictly above this triple."
  [0 9 0])

(def clone-fw-floor
  "Last firmware version without clone chip commands. Clone chip support
  needs a version strictly above this triple."
  [0 9 0])

(def feature-bits
  "US_FEATURES reply bits, from usbsid_protocol.h. Bit 1 (0x02) is unused."
  {:rp2350    0x01
   :rgbvu     0x04
   :piouart   0x08
   :net       0x10
   :nsd       0x20
   :sidstream 0x40
   :emulator  0x80})

(defn decode-features
  "Features byte to a map of feature key to boolean, nil when the input is
   not an integer."
  [fbyte]
  (when (integer? fbyte)
    (into {} (map (fn [[k m]] [k (pos? (bit-and (long fbyte) m))])) feature-bits)))

(defn supports?
  "True when a connection map supports the capability key. Read
   :fw-version and :features from the connection. Unknown version means
   unsupported, as does a missing features byte for a feature bit
   capability."
  [connection cap]
  (let [fw     (:fw-version connection)
        feats  (decode-features (:features connection))
        v08?   (fw-at-least? fw [0 8 0])
        fresh? (fw-newer-than? fw unreleased-fw-floor)]
    (boolean
     (case cap
       :features-byte  (and v08? (some? feats))
       :midi-state     v08?
       :sysex          v08?
       :sid-patch-dump fresh?
       :ccmap          fresh?
       :clone          (fw-newer-than? fw clone-fw-floor)
       :c64-app        (and fresh? (:emulator feats))
       :net            (and v08? (:net feats))
       :wifi           (and v08? (:net feats))
       :nsd            (and v08? (:nsd feats))
       :bt-nsd         (and v08? (:net feats))
       false))))


;;; Fixed things

(def clock-rates
  [{:key :default :label "DEFAULT (1.000 MHz)" :value 1000000 :id 0}
   {:key :pal     :label "PAL     (0.985 MHz)" :value 985248  :id 1}
   {:key :ntsc    :label "NTSC    (1.023 MHz)" :value 1022727 :id 2}
   {:key :drean   :label "DREAN   (1.023 MHz)" :value 1023440 :id 3}
   {:key :ntsc2   :label "NTSC2   (1.023 MHz)" :value 1022730 :id 4}])

(def clock-rate-by-id
  (into {} (map (fn [c] [(:id c) c]) clock-rates)))

(def clock-rate-by-key
  (into {} (map (fn [c] [(:key c) c]) clock-rates)))

(def chip-types
  [{:key :real     :label "Real SID" :id 0}
   {:key :unknown  :label "Unknown"  :id 1}
   {:key :skpico   :label "SKPico"   :id 2}
   {:key :armsid   :label "ARMSID"   :id 3}
   {:key :arm2sid  :label "ARM2SID"  :id 4}
   {:key :fpgasid  :label "FPGASID"  :id 5}
   {:key :redipsid :label "RedipSID" :id 6}
   {:key :pdsid    :label "PDSID"    :id 7}
   {:key :backsid  :label "BackSID"  :id 8}
   {:key :sidemu   :label "SIDEmu"   :id 9}
   {:key :tesid    :label "TESID"    :id 10}])

(def chip-type-by-id
  (into {} (map (fn [c] [(:id c) c]) chip-types)))

(def chip-type-by-key
  (into {} (map (fn [c] [(:key c) c]) chip-types)))

(comment
  "For reference only"
  "Legacy (v0.5.x / v0.6.x firmware) chiptype + clonetype enums."
  "Firmware split chip class (real/clone/unknown) and clone subtype across"
  "two bytes (config_array bytes 12+13 / 23+24). v0.7+ collapsed them into"
  "the single flat `chip-types` enum above"

  (def legacy-chiptypes
    [{:key :real    :id 0}
     {:key :clone   :id 1}
     {:key :unknown :id 2}])

  (def legacy-clonetypes
    [{:key :disabled :id 0}
     {:key :other    :id 1}
     {:key :skpico   :id 2}
     {:key :armsid   :id 3}
     {:key :fpgasid  :id 4}
     {:key :redipsid :id 5}])

  "Forward map: legacy {chiptype-id, clonetype-id} -> v0.7 flat chip-types :key."
  "Used when reading a config from a legacy board into the unified UI model."
  "- chiptype=0 (real) collapses to :real regardless of clonetype."
  "- chiptype=2 (unknown) -> :unknown."
  "- chiptype=1 (clone) is dispatched by clonetype: disabled/other -> :unknown"
  "(no flat key for \"clone-but-unspecified\") the rest map to their named keys."
  )

(defn legacy->flat-chip
  "Combine legacy {chiptype, clonetype} byte values into a v0.7 flat chip-types :key."
  [chiptype clonetype]
  (case (int chiptype)
    0 :real
    2 :unknown
    1 (case (int clonetype)
        2 :skpico
        3 :armsid
        4 :fpgasid
        5 :redipsid
        :unknown) ; disabled / other / out-of-range
    :unknown))

(comment
  "Reverse map: v0.7 flat :key -> legacy {chiptype, clonetype} bytes."
  "Returns nil for keys that have no legacy equivalent (`:arm2sid` / `:pdsid` /"
  "`:backsid` / `:sidemu`) writer must drop+log those."
  )
(def flat-chip->legacy
  {:real     {:chiptype 0 :clonetype 0}
   :unknown  {:chiptype 2 :clonetype 0}
   :skpico   {:chiptype 1 :clonetype 2}
   :armsid   {:chiptype 1 :clonetype 3}
   :fpgasid  {:chiptype 1 :clonetype 4}
   :redipsid {:chiptype 1 :clonetype 5}})

(defn legacy-supports-chip?
  "True if the given flat chip-types :key has a legacy {chiptype, clonetype} mapping."
  [chip-key]
  (contains? flat-chip->legacy chip-key))

(comment
  "Per-firmware capability set. UI consults this to grey out controls the"
  "connected firmware does not understand"
  )
(def fw-capabilities
  {:legacy #{:clock :sockets :led :rgb :fmopl :stereo :audio-sw :mirrored}
   :v0_7   #{:clock :sockets :led :rgb :fmopl :stereo :audio-sw :mirrored
             :flipped :mixed :need-confirmation :socket_change_detect
             :last-preset :preset_auto_detect :rx-ring :clock-link
             :inband :midi-uart}})

(defn fw-supports?
  "True if a given firmware line exposes the given capability keyword."
  [fw-line capability]
  (contains? (get fw-capabilities fw-line (:v0_7 fw-capabilities))
             capability))

(def sid-types
  [{:key :unknown :label "Unknown" :id 0}
   {:key :na      :label "N/A"     :id 1}
   {:key :mos8580 :label "MOS8580" :id 2}
   {:key :mos6581 :label "MOS6581" :id 3}
   {:key :fmopl   :label "FMOpl"   :id 4}])

(def sid-type-by-id
  (into {} (map (fn [s] [(:id s) s]) sid-types)))

(def sid-type-by-key
  (into {} (map (fn [s] [(:key s) s]) sid-types)))

(def fmopl-sid-options
  [{:key 0   :label "Unknown"}
   {:key 1   :label "SID 1"}
   {:key 2   :label "SID 2"}
   {:key 3   :label "SID 3"}
   {:key 4   :label "SID 4"}
   {:key 255 :label "Disabled"}])

(def fmopl-sid-select-options
  "Selectable FMOpl SID numbers, 0 = not assigned"
  (vec (remove (comp #{255} :key) fmopl-sid-options)))

(def sid-to-use-options
  [{:key -1 :label "Off"}
   {:key  1 :label "SID 1"}
   {:key  2 :label "SID 2"}
   {:key  3 :label "SID 3"}
   {:key  4 :label "SID 4"}])

(def voltages
  [{:mos6581  "12v"}
   {:mos8580   "9v"}
   {:unknown   "9v"}
   {:skpico    "9v"}
   {:armsid    "9v"}
   {:arm2sid   "9v"}
   {:fpgasid   "9v"}
   {:redipsid  "9v"}
   {:pdsid     "9v"}
   {:backsid   "9v"}
   {:sidemu    "9v"}])

(def voltage-by-type
  (apply merge voltages))

(defn chipvoltage
  [chipkey sidkey]
  (or (if (= chipkey :real)
        (get voltage-by-type sidkey)
        (get voltage-by-type chipkey))
      "N/A"))

(def presets
  [{:key :single-s1     :label "SINGLE SID (Socket 1)"        :id  0}
   {:key :single-s2     :label "SINGLE SID (Socket 2)"        :id  1}
   {:key :dual-both     :label "DUAL SID (S1 + S2)"           :id  2}
   {:key :dual-s1       :label "DUAL SID (Socket 1 only)"     :id  3}
   {:key :dual-s2       :label "DUAL SID (Socket 2 only)"     :id  4}
   {:key :triple-s1     :label "TRIPLE (Dual S1 + Single S2)" :id  5}
   {:key :triple-s2     :label "TRIPLE (Single S1 + Dual S2)" :id  6}
   {:key :quad          :label "QUAD SID (4 chips)"           :id  7}
   {:key :mirrored      :label "MIRRORED (S2 = S1)"           :id  8}
   {:key :mirrored-dual :label "MIRRORED DUAL"                :id  9}
   {:key :dual-flipped  :label "DUAL FLIPPED"                 :id 10}
   {:key :quad-flipped  :label "QUAD FLIPPED"                 :id 11}
   {:key :quad-mixed    :label "QUAD MIXED"                   :id 12}
   {:key :quad-flipmix  :label "QUAD FLIP+MIX"                :id 13}])

(def preset-by-id
  (into {} (map (fn [p] [(:id p) p]) presets)))

(def preset-by-key
  (into {} (map (fn [p] [(:key p) p]) presets)))

(def initial-config
  {:clock-rate           :pal
   :socket-one           {:chiptype :unknown
                          :voltage  :unknown
                          :sid1     {:id 0    :addr 0x00 :type :unknown}
                          :sid2     {:id 0xFF :addr 0xFF :type :na}
                          :enabled  true
                          :dualsid  false}
   :socket-two           {:chiptype :unknown
                          :voltage  :unknown
                          :sid1     {:id 1    :addr 0x20 :type :unknown}
                          :sid2     {:id 0xFF :addr 0xFF :type :na}
                          :enabled  true
                          :dualsid  false}
   :led                  {:enabled true :idle-breathe false}
   :rgbled               {:enabled false :idle-breathe false :brightness 127 :sid-to-use -1}
   :cdc                  {:enabled true}
   :webusb               {:enabled true}
   :asid                 {:enabled true}
   :midi                 {:enabled true :emulator-app 0}
   :fmopl                {:sidno 0 :enabled false}
   :external-clock       false
   :clock-link           false
   :midi-uart            {:supported false :enabled false :gpio 17}
   :lock-clockrate       false
   :stereo-en            false
   :lock-audio-sw        false
   :mirrored             false
   :flipped              false
   :mixed                false
   :need-confirmation    false
   :socket_change_detect true
   :preset_auto_detect   true
   :rx-ring              true
   :inband               false
   :last-preset          :dual-both ; defaults to 2 dual-both
   :raw-config           nil}) ; save the raw config bytes just in case we need to verify things
