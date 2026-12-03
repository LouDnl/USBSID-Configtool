;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; pdsid_plan.clj (Configtool)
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


(ns usbsid.sid.pdsid-plan
  "PDsid settings as `usbsid.sid.bus` plans: item table, decode and read plan.
  Pure, no driver, no JavaFX. PDsid has no writable setting: the type changes
  through CLONE_SET_SIDTYPE only, and no plan writes `$1f`."
  (:require
   [usbsid.sid.items :as items]))

(def items
  "List the settings, all read only."
  [{:id :type :label "SID type" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :ro true}
   {:id :fw-version :label "Firmware version" :kind :text :ro true}])


;;; Plan guard

(def exit-steps
  "Leave config mode."
  [[:w 0x1D 0x00 6]])

(def ^:private allowed-writes
  #{[0x1D 0x50] [0x1D 0x00] [0x1E 0x44]})

(defn check-plan
  "Return a refusal message when `plan` could leave the PDsid whitelist, else
  nil. Only the config mode writes of `$1d` and `$1e` pass."
  [{:keys [enter body exit]}]
  (if (not= exit-steps (vec exit))
    "refused: the plan has no exit block"
    (some (fn [[kind off v]]
            (when (and (= :w kind) (not (allowed-writes [off v])))
              (format "refused: write $%02X = $%02X is outside the whitelist" off v)))
          (concat enter body))))

(defn- checked [plan]
  (when-let [m (check-plan plan)] (items/refuse! m :whitelist))
  plan)


;;; Read

(def ^:private enter-steps
  "Enter config mode and check the identity `S`."
  [[:w 0x1D 0x50 6] [:cyc 4] [:w 0x1E 0x44 6] [:cyc 4]
   [:r 0x1E 6] [:expect 0x53]])

(defn read-plan
  "Return a plan that reads the type byte twice (tags `[:type n]`) and
  version byte (tag `:fw`)."
  []
  (checked {:enter enter-steps
            :body  [[:r 0x1F 6 [:type 0]]
                    [:r 0x1F 6 [:type 1]]
                    [:r 0x1D 6 :fw]]
            :exit  exit-steps}))

(defn decode-read
  "Decode the `by-tag` map of a `read-plan` result. Return `{:image {:type
  byte :fw byte}}`, or `{:error text}` on a missing read or two type reads
  that differ in bit 0."
  [by-tag]
  (let [a  (get by-tag [:type 0])
        b  (get by-tag [:type 1])
        fw (get by-tag :fw)]
    (cond
      (not (and a b fw))             {:error "incomplete reply"}
      (not= (bit-and a 1) (bit-and b 1))
      {:error (format "unstable read of the type byte ($%02X then $%02X)" a b)}
      :else                          {:image {:type a :fw fw}})))

(defn values
  "Return the value map of register image `image`."
  [{:keys [type fw]}]
  (cond-> {}
    type (assoc :type (bit-and type 1))
    fw   (assoc :fw-version (format "$%02X %d" fw fw))))
