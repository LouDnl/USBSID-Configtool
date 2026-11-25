;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; backsid_plan.clj (Configtool)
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


(ns usbsid.sid.backsid-plan
  "BackSID settings as `usbsid.sid.bus` plans: item table, decode and read
  plan. Pure, no driver, no JavaFX.

  A value is selected by writing its index to `$1b` and read from `$1f`. No
  config mode is opened. BackSID has no raw writable setting: the filter type
  changes through CLONE_SET_SIDTYPE only."
  (:require
   [usbsid.sid.items :as items]))

(def items
  "List the settings, all read only."
  [{:id :filter :label "Filter type" :kind :enum :range [0 2]
    :labels ["6581" "Mixed" "8580"] :ro true}
   {:id :fw-version :label "Firmware version" :kind :text :ro true}
   {:id :hw-rev :label "Hardware revision" :kind :hex :ro true}])

(def ^:private filter-index 0x03)

(def ^:private info-indexes
  "Map each read only value to its register index."
  [[:major 0x40] [:minor 0x41] [:patch 0x42] [:hw 0x45]])

(def ^:private filter-tries 4)


;;; Plan guard

(def ^:private allowed-indexes
  (into #{filter-index} (map second) info-indexes))

(defn check-plan
  "Return a refusal message when `plan` could leave the BackSID whitelist, else
  nil. Only index writes to `$1b` of the known values pass, an exit block does
  not exist."
  [{:keys [enter body exit]}]
  (if (seq exit)
    "refused: a BackSID plan has no exit block"
    (some (fn [[kind off v]]
            (when (and (= :w kind)
                       (not (and (= 0x1B off) (allowed-indexes v))))
              (format "refused: write $%02X = $%02X is outside the whitelist" off v)))
          (concat enter body))))

(defn- checked [plan]
  (when-let [m (check-plan plan)] (items/refuse! m :whitelist))
  plan)


;;; Read

(defn- read-steps [index tag]
  [[:w 0x1B index 6] [:ms 33] [:r 0x1F 6 tag]])

(defn read-plan
  "Return the plan that reads the filter type four times (tags `[:filter n]`)
  and the version and hardware bytes (tags `:major` `:minor` `:patch` `:hw`)."
  []
  (checked
   {:enter []
    :body  (vec (concat
                 (mapcat #(read-steps filter-index [:filter %]) (range filter-tries))
                 (mapcat (fn [[tag index]] (read-steps index tag)) info-indexes)))
    :exit  []}))

(defn- stable-filter
  "Return the first of two equal consecutive replies of at most 2, else nil."
  [replies]
  (some (fn [[a b]] (when (and (= a b) (<= a 2)) a))
        (partition 2 1 replies)))

(defn decode-read
  "Decode the `by-tag` map of a `read-plan` result. Return `{:image {:filter
  :major :minor :patch :hw}}`, or `{:error text}` on a missing read or an
  unstable filter type."
  [by-tag]
  (let [replies (mapv #(get by-tag [:filter %]) (range filter-tries))
        info    (into {} (map (fn [[tag _]] [tag (get by-tag tag)])) info-indexes)]
    (if (some nil? (concat replies (vals info)))
      {:error "incomplete reply"}
      (if-let [f (stable-filter replies)]
        {:image (assoc info :filter f)}
        {:error "unstable read of the filter type"}))))

(defn values
  "Return the value map of register image `image`."
  [{:keys [major minor patch hw] f :filter}]
  (cond-> {}
    f                        (assoc :filter f)
    (and major minor patch)  (assoc :fw-version (format "%d.%d.%d" major minor patch))
    hw                       (assoc :hw-rev (format "$%02X" hw))))
