;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; items.clj (Configtool)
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


(ns usbsid.sid.items
  "Helpers of the clone chip setting tables. An item is a map with `:id`
  `:label` `:kind` (`:enum` `:int` `:hex` `:text`), `:labels` (enum names by
  value), `:range` `[lo hi]`, `:default` (chip default)
  and `:ro` (never written). Pure.")

(defn item
  "Return the item of `id` in `items`, nil when unknown."
  [items id]
  (first (filter #(= id (:id %)) items)))

(defn writable?
  "True when item `id` exists and is not read only."
  [items id]
  (let [i (item items id)] (boolean (and i (not (:ro i))))))

(defn value-error
  "Return a message when `v` is not a value that may be written to item `id`,
  else nil."
  [items id v]
  (let [{:keys [label ro] [lo hi] :range :as it} (item items id)]
    (cond
      (nil? it)          (format "unknown item %s" (pr-str id))
      ro                 (format "%s is read only" label)
      (not (integer? v)) (format "%s needs a whole number" label)
      (not (<= lo v hi)) (format "%s: %d is outside %d..%d" label v lo hi))))

(defn coerce-input
  "Convert widget input `x` for item `id` into a value: an enum label gives
  its index, a number is rounded. Nil when it does not fit."
  [items id x]
  (when-let [it (item items id)]
    (cond
      (string? x) (let [i (.indexOf ^java.util.List (vec (:labels it)) x)]
                    (when-not (neg? i) i))
      (number? x) (long (Math/round (double x)))
      :else       nil)))

(defn value-label
  "Return the display text of value `v` of item `id`, \"unknown\" for nil."
  [items id v]
  (let [it (item items id)]
    (cond (nil? v) "unknown"
          (= :enum (:kind it)) (or (nth (:labels it) v nil) (str v))
          :else (str v))))

(defn changed-set
  "Return {item-id value} of writable entries of `staged` that differ
  from the value map `values`."
  [items staged values]
  (into {} (filter (fn [[id v]]
                     (and (writable? items id) (not= v (get values id)))))
        staged))

(defn defaults
  "Return {item-id value} of writable items with a `:default` that differs
  from the value map `values`."
  [items values]
  (changed-set items
               (into {} (keep (fn [{:keys [id default]}] (when (some? default) [id default])))
                     items)
               values))

(defn pending
  "Return {sid {item-id value}} of `staged` values ({sid {item-id
  value}}) that differ from the register images `raws` ({sid image}), decoded
  by `values-fn`. A SID without an image or without a change is left out."
  [items values-fn staged raws]
  (into {} (keep (fn [[sid wishes]]
                   (when-let [raw (get raws sid)]
                     (when-let [c (not-empty (changed-set items wishes (values-fn raw)))]
                       [sid c]))))
        staged))

(defn refuse!
  "Throw the refusal `ex-info` of a plan builder."
  [msg reason]
  (throw (ex-info msg {:reason reason :refused true})))

(defn check-values!
  "Throw a refusal when `wishes` ({item-id value}) is empty or holds an entry
  that may not be written."
  [items wishes]
  (when (empty? wishes)
    (refuse! "nothing to write" :empty))
  (doseq [[id v] wishes]
    (when-let [m (value-error items id v)] (refuse! m :value))))
