;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; patchio.clj (Configtool)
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


(ns usbsid.midi.patchio
  "Patch library file access: usbsid-patch JSON and raw .syx. Every function
  returns a result map and never throws."
  (:require
   [usbsid.midi.files :as files])
  (:import
   [java.nio.file Files Paths]))

(defn- io-error [^Throwable t]
  {:error :io :message (or (.getMessage t) (str (class t)))})

(defn- path-of [f] (Paths/get (str f) (make-array String 0)))

(defn save-patch-json!
  "Write patch data as usbsid-patch JSON to a file (path or File). Option
  :name stores a label. Return {:ok true} or {:error kw}."
  [file kind data & opts]
  (try
    (spit file (apply files/patch-json kind data opts))
    {:ok true}
    (catch clojure.lang.ExceptionInfo e
      {:error (or (:reason (ex-data e)) :invalid) :field (:field (ex-data e))})
    (catch Throwable t (io-error t))))

(defn load-patch-json
  "Read a usbsid-patch JSON file. Return {:kind :data :name} or {:error kw}."
  [file]
  (try
    (files/parse-patch-json (slurp file))
    (catch Throwable t (io-error t))))

(defn export-syx!
  "Write items [{:kind :index :data}] as DATA frames to a .syx file.
  Return {:ok true} or {:error kw}."
  [file items]
  (try
    (Files/write (path-of file) (files/syx-bytes items)
                 (make-array java.nio.file.OpenOption 0))
    {:ok true}
    (catch clojure.lang.ExceptionInfo e
      {:error (or (:reason (ex-data e)) :invalid) :field (:field (ex-data e))})
    (catch Throwable t (io-error t))))

(defn import-syx
  "Read a .syx file. Return files/parse-syx result or {:error kw}."
  [file]
  (try
    (files/parse-syx (Files/readAllBytes (path-of file)))
    (catch Throwable t (io-error t))))
