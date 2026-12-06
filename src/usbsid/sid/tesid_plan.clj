;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; tesid_plan.clj (Configtool)
;; This file is part of USBSID-Configtool (https://github.com/LouDnl/USBSID-Configtool)
;; File author: Thomas Jansson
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

(ns usbsid.sid.tesid-plan
  "TESID settings as a `usbsid.sid.bus` write plan. Pure, no driver, no JavaFX.

  TESID R2 is write only: nothing is read back. The filter mode is one write
  to `$1c`. The four alternate waveforms share one write to `$1d` after `T`
  to `$1f` and `Q` to `$1e`. The SID type changes through CLONE_SET_SIDTYPE
  only."
  (:require
   [usbsid.sid.items :as items]))

(def items
  "List the settings, all write only."
  [{:id :filter :label "Filter mode" :kind :enum :range [0 1]
    :labels ["Normal" "Circuit-bent"]}
   {:id :alt-triangle :label "NES triangle" :kind :enum :range [0 1]
    :labels ["Off" "On"] :bit 0x01}
   {:id :alt-saw :label "Sine instead of saw" :kind :enum :range [0 1]
    :labels ["Off" "On"] :bit 0x02}
   {:id :alt-pulse :label "Big square instead of pulse" :kind :enum :range [0 1]
    :labels ["Off" "On"] :bit 0x04}
   {:id :alt-noise :label "NES noise" :kind :enum :range [0 1]
    :labels ["Off" "On"] :bit 0x08}])

(def defaults
  "Map each setting to its value at power-up."
  {:filter 0 :alt-triangle 0 :alt-saw 0 :alt-pulse 0 :alt-noise 0})

(def ^:private cmd-cycles
  "Cycles before each write, TherapSID holds CS 25 us."
  30)


;;; Plan guard

(defn check-plan
  "Return a refusal message when `plan` could leave the TESID whitelist, else
  nil. Only `$1c = $e0..$e1` and the `$1f = T`, `$1e = Q`, `$1d = $c0..$cf`
  sequence pass, no reads and no exit block."
  [{:keys [enter body exit]}]
  (if (seq exit)
    "refused: a TESID plan has no exit block"
    (loop [[[kind off v] & more] (concat enter body)
           seq-at 0]
      (cond
        (nil? kind)                     (when (pos? seq-at) "refused: the waveform sequence is not complete")
        (not= :w kind)                  "refused: a TESID plan has no reads"
        (and (zero? seq-at) (= 0x1C off) (<= 0xE0 v 0xE1)) (recur more 0)
        (and (zero? seq-at) (= 0x1F off) (= 0x54 v))       (recur more 1)
        (and (= 1 seq-at) (= 0x1E off) (= 0x51 v))         (recur more 2)
        (and (= 2 seq-at) (= 0x1D off) (<= 0xC0 v 0xCF))   (recur more 0)
        :else (format "refused: write $%02X = $%02X is outside the whitelist" off v)))))

(defn- checked [plan]
  (when-let [m (check-plan plan)] (items/refuse! m :whitelist))
  plan)


;;; Write

(defn waveform-bits
  "Return the `$1d` bits of value map `values`."
  [values]
  (reduce (fn [acc {:keys [id bit]}]
            (if (and bit (= 1 (get values id))) (bit-or acc bit) acc))
          0 items))

(defn write-plan
  "Return the plan that sends every setting of value map `values`: the
  filter write, then the waveform sequence."
  [values]
  (checked
   {:enter []
    :body  [[:w 0x1C (bit-or 0xE0 (get values :filter 0)) cmd-cycles]
            [:w 0x1F 0x54 cmd-cycles]
            [:w 0x1E 0x51 cmd-cycles]
            [:w 0x1D (bit-or 0xC0 (waveform-bits values)) cmd-cycles]]
    :exit  []}))
