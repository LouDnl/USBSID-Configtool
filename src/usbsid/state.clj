;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; state.clj (Configtool)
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

(ns usbsid.state
  "Fluid stuff"
  (:require
   [clojure.java.io :as io]
   [clojure.string :refer [trim-newline]]
   [usbsid.config-model :as model]
   [usbsid.logging :as logging]))


;;; The state of the ... whatever

(defn fw-version->line
  "Map a firmware version string to a config-schema branch keyword.
   v0.5.x / v0.6.x firmware share one byte layout (`:legacy`).
   v0.7+ firmware uses the current layout (`:v0_7`).
   Anything unparsable assumes newest schema (`:unknown`) since older
   boards are the minority. Returns one of #{:legacy :v0_7 :unknown}."
  [fw]
  (or (when (string? fw)
        (when-let [[_ maj min upd] (re-find #"^v?(\d+)\.(\d+)\.(\d+)" fw)]
          (let [M  (Long/parseLong maj)   ; major
                m  (Long/parseLong min)   ; minor
                _u (Long/parseLong upd)] ; update
            (cond
              (and (zero? M) (<= m 6))  :legacy ; 0.1.0 ~  0.6.4
              (or
               (and (zero? M) (>= m 7)) ; 0.7.0+
               (>= M 1)) :v0_7 ; or 1.0.0+
              :else                     :unknown)))) ; usually when not connected
      :unknown)) ; usually when not connected

(def initial-state
  {:connection     {:status        :disconnected
                    :fw-version    nil
                    :pcb-version   nil
                    :fw-line       :unknown
                    :config-status :none
                    :chipone       :unknown
                    :chiptwo       :unknown}
   :config         model/initial-config
   :boards         {:detected []
                    :selected nil} ; serial of the board to open
   :active-section :welcome
   :log            [(format
                     "USBSID-Configtool v%s"
                     (trim-newline (slurp (io/resource ".version"))))]
   :dirty          false
   :hover-popup    nil})

(def *state (atom initial-state))

(defmacro log!
  "Logging wrapper. Appends msg to UI log buffer + emits INFO to JUL with the
   caller's namespace + source line preserved (via `logging/info!`).
   Macro form so a call-site's `*ns*` and `(:line (meta &form))` reach the
   LogRecord - a defn here would always show `usbsid.state` and line 56."
  [msg]
  `(do
     (swap! usbsid.state/*state update :log conj ~msg)
     (logging/info! ~(str *ns*) ~(:line (meta &form)) ~msg)))

(defn set-section!
  "Active section changer"
  [section]
  (swap! *state assoc :active-section section))

(defn set-config-value!
  "Change a config value"
  [path value]
  (swap! *state
         #(-> %
              (assoc-in (into [:config] path) value)
              (assoc :dirty true))))

(declare prune-clone-ui)

(defn set-chiptype!
  "Change the chiptype for extra panels"
  [chipkey value]
  (swap! *state (fn [s] (prune-clone-ui (assoc-in s [:connection chipkey] value)))))

(defn set-connection!
  "Update connection status"
  [status fw pcb]
  (swap! *state
         (fn [s]
           (-> s
               (assoc :connection
                      {:status        status
                       :fw-version    fw
                       :pcb-version   pcb
                       :fw-line       (fw-version->line fw)
                       :config-status :none
                       :chipone       :unknown
                       :chiptwo       :unknown})
               (dissoc :clone-ui)))))


;;; MIDI UI state

(defn midi-ui-update!
  "Apply `f` with `args` to the :midi-ui map. Return the new map."
  [f & args]
  (:midi-ui (swap! *state update :midi-ui (fn [m] (apply f (or m {}) args)))))

(defn midi-ui-assoc!
  "Assoc key/value pairs into the :midi-ui map. Return the new map."
  [& kvs]
  (apply midi-ui-update! assoc kvs))

(defn midi-ui-try-busy!
  "Set :busy when it is clear. Return true when this call set it."
  []
  (let [[old _] (swap-vals! *state update :midi-ui
                            (fn [m] (let [m (or m {})]
                                      (if (:busy m) m (assoc m :busy true)))))]
    (not (:busy (:midi-ui old)))))


;;; Network UI state

(defn net-ui-update!
  "Apply `f` with `args` to the :net-ui map. Return a new map. That map
   holds a staged form, field errors, :busy and :msg. It never holds the
   PSK."
  [f & args]
  (:net-ui (swap! *state update :net-ui (fn [m] (apply f (or m {}) args)))))

(defn net-ui-assoc!
  "Assoc key/value pairs into the :net-ui map. Return the new map."
  [& kvs]
  (apply net-ui-update! assoc kvs))

(defn net-ui-try-busy!
  "Set :busy when it is clear. Return true when this call set it."
  []
  (let [[old _] (swap-vals! *state update :net-ui
                            (fn [m] (let [m (or m {})]
                                      (if (:busy m) m (assoc m :busy true)))))]
    (not (:busy (:net-ui old)))))


;;; Test tone UI state

(defn tone-ui-update!
  "Apply `f` with `args` to the :tone-ui map. Return a new map. That map
   holds :sid (number), :wave (key), :busy and :msg."
  [f & args]
  (:tone-ui (swap! *state update :tone-ui (fn [m] (apply f (or m {}) args)))))

(defn tone-ui-assoc!
  "Assoc key/value pairs into the :tone-ui map. Return the new map."
  [& kvs]
  (apply tone-ui-update! assoc kvs))

(defn tone-ui-try-busy!
  "Set :busy when it is clear. Return true when this call set it."
  []
  (let [[old _] (swap-vals! *state update :tone-ui
                            (fn [m] (let [m (or m {})]
                                      (if (:busy m) m (assoc m :busy true)))))]
    (not (:busy (:tone-ui old)))))


;;; Clone chip UI state

(def clone-socket-keys
  "Socket keys of a `:clone-ui` map entry."
  [:socket-one :socket-two])

(def ^:private socket-chip-key
  {:socket-one :chipone
   :socket-two :chiptwo})

(defn prune-clone-ui
  "Return state `s` without `:clone-ui` socket entries whose `:chip` is
   not the chip detected in that socket. An entry without `:chip` stays."
  [s]
  (if-let [ui (:clone-ui s)]
    (assoc s :clone-ui
           (reduce (fn [m sk]
                     (let [chip (get-in m [sk :chip])]
                       (if (and chip
                                (not= chip (get-in s [:connection (socket-chip-key sk)])))
                         (dissoc m sk)
                         m)))
                   ui clone-socket-keys))
    s))

(defn clone-ui-update!
  "Apply `f` with `args` to the :clone-ui map ({socket-key entry} plus
   :selected). Return the new map. An entry holds :chip, :caps, :busy, :msg,
   :type-staged, :sid-msgs and, for chip settings, :values and :staged, plus
   :u64fw, SKPico firmware line of the last settings read."
  [f & args]
  (:clone-ui (swap! *state update :clone-ui (fn [m] (apply f (or m {}) args)))))

(defn clone-ui-assoc!
  "Assoc key/value pairs into the :clone-ui entry of `socket-key`. Return the
   new :clone-ui map."
  [socket-key & kvs]
  (clone-ui-update! (fn [m] (update m socket-key (fn [e] (apply assoc (or e {}) kvs))))))

(defn clone-busy?
  "True when any socket entry of :clone-ui map `ui` is busy. One session
   runs at a time, whatever the socket."
  [ui]
  (boolean (some #(get-in ui [% :busy]) clone-socket-keys)))

(defn clone-ui-try-busy!
  "Set :busy on the entry of `socket-key` when no entry is busy. Return true
   when this call set it."
  [socket-key]
  (let [[old _] (swap-vals! *state update :clone-ui
                            (fn [m] (let [m (or m {})]
                                      (if (clone-busy? m)
                                        m
                                        (assoc-in m [socket-key :busy] true)))))]
    (not (clone-busy? (:clone-ui old)))))
