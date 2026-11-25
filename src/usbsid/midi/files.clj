;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; files.clj (Configtool)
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

(ns usbsid.midi.files
  "CC map preset text (usbsid-ccmap, version 1), patch library text
  (usbsid-patch, version 1) and raw .syx bytes. Pure, no file access."
  (:require
   [clojure.data.json :as json]
   [clojure.string :as string]
   [usbsid.midi.patch :as pt]
   [usbsid.midi.sysex :as sx]))


(defn entries->vector
  "Turn an entries map (id -> number or nil) into a 64 item vector."
  [entries]
  (mapv #(get entries %) (range sx/fn-count)))

(defn preset-json
  "Return the preset JSON text for an entries map."
  [entries]
  (str (json/write-str (sx/ccmap->preset (entries->vector entries)) :indent true)
       "\n"))

(defn parse-preset
  "Parse preset JSON text. Return {:plan {id number}} or {:error kw}.
  Errors: :bad-json, plus the preset->ccmap errors (:not-a-preset,
  :unknown-name, :illegal-number, :duplicate, with :name)."
  [text]
  (let [data (try (json/read-str text) (catch Exception _ ::bad))]
    (cond
      (= ::bad data) {:error :bad-json}
      (not (map? data)) {:error :not-a-preset}
      :else (sx/preset->ccmap data))))


;;; Patch library (usbsid-patch, version 1)

(def patch-format "usbsid-patch")
(def patch-version 1)

(defn patch->json-map
  "Build the file map for patch data of a kind. Option :name adds a label.
  Fields are keyed by their underscore names, an arp table is
  {offsets, loop_start, step_count}."
  [kind data & {:keys [name]}]
  (cond-> {"format" patch-format "version" patch-version
           "kind" (clojure.core/name kind)}
    name (assoc "name" name)
    true (assoc "patch"
                (if (= :arp kind)
                  {"offsets" (vec (:offsets data))
                   "loop_start" (:loop-start data)
                   "step_count" (:step-count data)}
                  (into (array-map)
                        (map (fn [{:keys [key]}] [(pt/field-json-name key) (get data key)]))
                        (if (= :sid kind) pt/sid-fields pt/fmopl-fields))))))

(defn patch-json
  "Return the usbsid-patch JSON text for patch data of a kind. Throw
  ex-info when the data is not valid for the kind."
  [kind data & opts]
  (when-let [{:keys [reason field]} (pt/validate-data kind data)]
    (throw (ex-info (str "Illegal patch data: " (clojure.core/name reason))
                    {:reason reason :field field :kind kind})))
  (str (json/write-str (apply patch->json-map kind data opts) :indent true) "\n"))

(defn- key->kw [s] (keyword (string/replace s "_" "-")))

(defn parse-patch-json
  "Parse usbsid-patch JSON text. Return {:kind k :data d :name s-or-nil}
  or {:error kw}. Errors: :bad-json, :not-a-patch, :bad-kind, plus the
  validate-data reasons (:missing-field, :bad-value, :out-of-range,
  :unknown-field, :bad-offsets, with :field)."
  [text]
  (let [m (try (json/read-str text) (catch Exception _ ::bad))]
    (cond
      (= ::bad m) {:error :bad-json}
      (not (and (map? m) (= patch-format (get m "format"))
                (= patch-version (get m "version")) (map? (get m "patch"))))
      {:error :not-a-patch}
      :else
      (let [kind (some #(when (= (clojure.core/name %) (get m "kind")) %) (keys pt/kinds))
            p    (get m "patch")]
        (if-not kind
          {:error :bad-kind}
          (let [data (if (= :arp kind)
                       {:offsets    (get p "offsets")
                        :loop-start (get p "loop_start")
                        :step-count (get p "step_count")}
                       (into {} (map (fn [[k v]] [(key->kw k) v])) p))
                err  (pt/validate-data kind data)]
            (if err
              {:error (:reason err) :field (:field err)}
              {:kind kind :data data :name (get m "name")})))))))


;;; Raw .syx (DATA frames 0x22 / 0x25 / 0x29)

(defn syx-bytes
  "Return the .syx content for items [{:kind k :index i :data d}] as a
  byte array: one DATA frame per item, in order."
  ^bytes [items]
  (byte-array (map unchecked-byte
                   (mapcat (fn [{:keys [kind index data]}]
                             (pt/patch-data-frame kind index data))
                           items))))

(defn parse-syx
  "Parse .syx bytes (byte array or ints). Accept DATA and LOAD frames of
  every kind, skip anything else. Return {:items [{:kind :index :data}]
  :skipped n} or {:error :no-patch-frames}."
  [bs]
  (let [frames (pt/split-frames bs)
        items  (into []
                     (keep (fn [f]
                             (when-let [k (pt/detect-kind f)]
                               (assoc (pt/parse-patch-data k f) :kind k))))
                     frames)]
    (if (empty? items)
      {:error :no-patch-frames}
      {:items items :skipped (- (count frames) (count items))})))
