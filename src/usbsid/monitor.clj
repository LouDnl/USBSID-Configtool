;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; monitor.clj (Configtool)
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

(ns usbsid.monitor
  "Run one periodic task on a daemon thread."
  (:import
   [java.util.concurrent Executors ScheduledExecutorService ThreadFactory
    TimeUnit]))

(def ^:private stop-wait-ms
  "Longest wait in `stop!` for a running task."
  2000)

(defonce ^:private executor (atom nil))

(defonce ^:private lifecycle (Object.))

(defn- daemon-factory
  "Return a factory of daemon threads."
  ^ThreadFactory []
  (reify ThreadFactory
    (newThread [_ task]
      (doto (Thread. task "usbsid-monitor")
        (.setDaemon true)))))

(defn running?
  "True while a task is scheduled."
  []
  (some? @executor))

(defn stop!
  "Stop the scheduled task and wait a short while for a running one, without an
  interrupt. Do nothing when stopped."
  []
  (locking lifecycle
    (when-let [^ScheduledExecutorService pool @executor]
      (reset! executor nil)
      (.shutdown pool)
      (.awaitTermination pool stop-wait-ms TimeUnit/MILLISECONDS))))

(defn start!
  "Run `task` (no args) every `period-ms`, the first time after one period.
  Replace a running task. A throwing `task` ends its schedule."
  [task period-ms]
  (locking lifecycle
    (stop!)
    (let [pool (Executors/newSingleThreadScheduledExecutor (daemon-factory))]
      (.scheduleWithFixedDelay pool ^Runnable task (long period-ms)
                               (long period-ms) TimeUnit/MILLISECONDS)
      (reset! executor pool))))
