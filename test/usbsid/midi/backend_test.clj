;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; backend_test.clj (Configtool)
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

(ns usbsid.midi.backend-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.midi.backend :as be]
   [usbsid.midi.sysex :as sx]
   [usbsid.midi.transport :as tr]))

(def initial
  "Board map (96 slots, the pages hold 24 ids each): ids 0-3 assigned 10-13, id 5 = 20, fixed ids 52-63 = 100-111."
  (vec (for [i (range 96)]
         (cond (<= 64 i) nil
               (<= 52 i) (+ 48 i)
               (<= i 3) (+ 10 i)
               (= i 5) 20
               :else nil))))

(defn- board
  "Return [script state-atom]. Simulates a board: SET writes (unless
  :refuse? is true), DUMP replies with a DATA frame, RESET applies."
  [& {:keys [refuse?] :or {refuse? false}}]
  (let [st (atom initial)]
    [(fn [f]
       (let [cmd (nth f 2)]
         (condp = cmd
           sx/cmd-ccmap-set
           (do (when-not refuse?
                 (let [v (+ (bit-shift-left (nth f 4) 4) (nth f 5))]
                   (swap! st assoc (nth f 3) (when (not= v 0xFF) v))))
               nil)
           sx/cmd-ccmap-dump
           (let [p (nth f 3)]
             [(sx/ccmap-data-frame p (subvec @st (* p 24) (* (inc p) 24)))])
           sx/cmd-ccmap-reset
           (do (swap! st (fn [m]
                           (if (= (nth f 3) sx/reset-clear)
                             (vec (concat (repeat 52 nil) (subvec m 52)))
                             initial)))
               nil)
           nil)))
     st]))

(defn- setup [& opts]
  (let [[script st] (apply board opts)
        t (tr/fake-transport {:script script :pace-ms 0})]
    (tr/open! t nil)
    {:t t :st st :b (be/sysex-backend t {:send-timeout-ms 5})}))

(defn- frames [t] (mapv :frame (tr/sent t)))

(deftest read-assembles-64
  (let [{:keys [b t]} (setup)
        r (be/ccmap-read! b)]
    (is (= 64 (count (:entries r))))
    (is (= 10 (get-in r [:entries 0])))
    (is (nil? (get-in r [:entries 4])))
    (is (= 111 (get-in r [:entries 63])))
    (is (= 4 (count (frames t))))))

(deftest read-failure
  (let [t (tr/fake-transport {:script (constantly nil) :pace-ms 0})
        _ (tr/open! t nil)
        b (be/sysex-backend t)]
    (is (= {:error :read-failed} (with-redefs [tr/default-timeout-ms 5]
                                     (be/ccmap-read! b))))))

(deftest set-success
  (let [{:keys [b t st]} (setup)]
    (be/ccmap-read! b)
    (is (= {:ok true} (be/ccmap-set! b 4 30)))
    (is (= 30 (nth @st 4)))
    (is (= [(sx/ccmap-set-frame 4 30) (sx/ccmap-dump-frame 0)]
           (subvec (frames t) 4)))
    (testing "unassign"
      (is (= {:ok true} (be/ccmap-set! b 5 nil)))
      (is (nil? (nth @st 5))))
    (testing "page 2 id"
      (is (= {:ok true} (be/ccmap-set! b 30 77)))
      (is (= (sx/ccmap-dump-frame 1) (peek (frames t)))))))

(deftest set-refused-by-board
  (let [{:keys [b t]} (setup :refuse? true)]
    (be/ccmap-read! b)
    (is (= {:error :refused-by-board} (be/ccmap-set! b 4 30)))
    (is (= [(sx/ccmap-set-frame 4 30) (sx/ccmap-dump-frame 0)]
           (subvec (frames t) 4)))))

(deftest local-refusal-sends-nothing
  (let [{:keys [b t]} (setup)]
    (be/ccmap-read! b)
    (let [n (count (frames t))]
      (is (= {:error :duplicate} (be/ccmap-set! b 4 10)))
      (is (= {:error :fixed-id} (be/ccmap-set! b 52 5)))
      (is (= {:error :reserved-number} (be/ccmap-set! b 4 118)))
      (is (= {:error :bad-number} (be/ccmap-set! b 4 117.5)))
      (is (= {:error :bad-number} (be/ccmap-set! b 4 200)))
      (is (= {:error :bad-id} (be/ccmap-set! b 64 5)))
      (is (= n (count (frames t)))))))

(deftest reset-rereads
  (let [{:keys [b t st]} (setup)]
    (be/ccmap-read! b)
    (be/ccmap-set! b 4 30)
    (let [r (be/ccmap-reset! b sx/reset-clear)
          fs (frames t)]
      (is (every? nil? (map (:entries r) (range 52))))
      (is (= 111 (get-in r [:entries 63])))
      (is (some #{(sx/ccmap-reset-frame 1)} fs))
      (is (= (mapv sx/ccmap-dump-frame (range 4)) (subvec fs (- (count fs) 4)))))
    (let [r (be/ccmap-reset! b sx/reset-defaults)]
      (is (= 10 (get-in r [:entries 0]))))
    (let [n (count (frames t))]
      (is (= {:error :bad-mode} (be/ccmap-reset! b 2)))
      (is (= n (count (frames t)))))
    (is (some? st))))

(deftest select-backend-table
  (doseq [[in out]
          [[{:cdc-ccmap? true  :midi-port-found? true  :midi-enabled? true}  {:backend :cdc :reason nil}]
           [{:cdc-ccmap? true  :midi-port-found? false :midi-enabled? false} {:backend :cdc :reason nil}]
           [{:cdc-ccmap? false :midi-port-found? true  :midi-enabled? true}  {:backend :sysex :reason nil}]
           [{:cdc-ccmap? false :midi-port-found? true  :midi-enabled? false} {:backend nil :reason :midi-disabled}]
           [{:cdc-ccmap? false :midi-port-found? false :midi-enabled? true}  {:backend nil :reason :no-midi-port}]
           [{:cdc-ccmap? false :midi-port-found? false :midi-enabled? false} {:backend nil :reason :unsupported}]
           [{} {:backend nil :reason :unsupported}]]]
    (is (= out (be/select-backend in)) (pr-str in))))

(deftest cdc-placeholder
  (let [b (be/cdc-backend)]
    (is (= {:error :not-implemented} (be/ccmap-read! b)))
    (is (= {:error :not-implemented} (be/ccmap-set! b 4 30)))
    (is (= {:error :not-implemented} (be/ccmap-reset! b 0)))))
