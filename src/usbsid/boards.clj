;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; boards.clj (Configtool)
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

(ns usbsid.boards
  "Apply the board selection rules to board maps. A board is a map with
  :serial, :product, :bus and :port (port numbers joined with dots). Identity
  is the serial number, case insensitive, USB location plays no part."
  (:require
   [clojure.string :as string]))

(def ^:private short-serial-length
  "Serial characters kept in a short label."
  8)

(def ^:private no-serial "<no serial>")

(defn pcb-version
  "Return PCB version at the end of product string `product`, as \"1.5\".
  Return nil without one."
  [product]
  (when product
    (second (re-find #"\sv(\d+(?:\.\d+)+)\s*$" product))))

(defn selectable?
  "True when `board` has a readable serial number."
  [board]
  (not (string/blank? (:serial board))))

(defn- port-text
  "Return \"port B-P.P\" for `board`, nil on an unknown location."
  [{:keys [bus port]}]
  (when-not (string/blank? port)
    (str "port " bus "-" port)))

(defn- label-with
  "Build a label for `board`, `serial-text` standing for a readable serial.
  Serial and PCB version, the USB location in place of a missing version. An
  unreadable serial always shows the location."
  [{:keys [product] :as board} serial-text]
  (let [version  (some->> (pcb-version product) (str "v"))
        location (port-text board)]
    (if (selectable? board)
      (cond
        version  (str serial-text " - " version)
        location (str serial-text " @ " location)
        :else    serial-text)
      (cond-> no-serial
        location (str " @ " location)
        version  (str " - " version)))))

(defn board-label
  "Return the full label of `board`, for example \"0123456789ABCDEF - v1.5\"."
  [board]
  (label-with board (:serial board)))

(defn short-board-label
  "Return label of `board` with its serial cut to its last characters, for
  example \"...89ABCDEF - v1.5\"."
  [{:keys [serial] :as board}]
  (let [n (count serial)]
    (label-with board (if (> n short-serial-length)
                        (str "..." (subs serial (- n short-serial-length)))
                        serial))))

(defn same-board?
  "True when `a` and `b` carry the same readable serial number, case
  insensitive. Accept any map with :serial."
  [a b]
  (boolean (and (selectable? a)
                (selectable? b)
                (= (string/lower-case (:serial a))
                   (string/lower-case (:serial b))))))

(defn picker-visible?
  "True when `boards` holds more than one detected board, unreadable ones
  included."
  [boards]
  (> (count boards) 1))

(defn- find-serial
  "Return the first entry of `boards` with serial `serial`, nil without one."
  [boards serial]
  (first (filter #(same-board? % {:serial serial}) boards)))

(defn default-selection
  "Return a board to preselect from `boards` for remembered serial
  `remembered`. Nil without a picker (opening takes no target), and nil when
  the remembered board is not detected."
  [boards remembered]
  (when (picker-visible? boards)
    (find-serial boards remembered)))

(defn reconnect-target
  "Return a board that an automatic reconnect opens: the entry of `boards` with
  serial `serial`, else nil. Never another board, a single attached one
  included."
  [boards serial]
  (find-serial boards serial))

(defn selected-board
  "Return the entry of `boards` with serial `serial`, nil without one or
  without a picker."
  [boards serial]
  (when (picker-visible? boards)
    (find-serial boards serial)))

(defn refreshed-selection
  "Return serial selected after a refresh to `boards`: `selected` while
  detected, else the remembered board, else nil. Nil without a picker."
  [boards selected remembered]
  (:serial (or (selected-board boards selected)
               (default-selection boards remembered))))

(defn choice-needed?
  "True when a picker shows without a selected board. CONNECT stays disabled."
  [boards selected]
  (and (picker-visible? boards)
       (nil? (selected-board boards selected))))

(defn connect-plan
  "Decide how a manual connect opens. `boards` is a fresh list, `selected`
  the serial selected before a refresh, `remembered` a saved serial. Return
  {:target serial}, empty for the first board, or {:refuse message}. A selected
  board gone from a list with a picker refuses, no other board takes its
  place."
  [boards selected remembered]
  (if-not (picker-visible? boards)
    {:target ""}
    (let [wanted (if (string/blank? selected) remembered selected)]
      (cond
        (find-serial boards wanted)
        {:target (:serial (find-serial boards wanted))}

        (string/blank? wanted)
        {:refuse "Choose a board before CONNECT"}

        :else
        {:refuse (str (if (same-board? {:serial wanted} {:serial remembered})
                        "Last board "
                        "Board ")
                      wanted " not found, choose a board")}))))

(defn choice-message
  "Return the text asking for a board choice, nil while no choice is needed.
  `remembered` is the saved serial."
  [boards selected remembered]
  (when (choice-needed? boards selected)
    (:refuse (connect-plan boards selected remembered))))
