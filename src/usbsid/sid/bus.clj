;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; bus.clj (Configtool)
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

(ns usbsid.sid.bus
  "Clone chip bus plans, packet merging, gate checks and the plan executor.

  Pure except `run-plan!` / `try-run-plan!`, which drive an injected `io`
  map. No Java driver, no JavaFX.

  Plan data: `{:enter [step ...] :body [step ...] :exit [step ...]}`.
  Steps (offsets relative to the chip base):

  - `[:w off val cyc]`   write `val`, `cyc` bus cycles waited before it
  - `[:r off cyc]`       read, optional 4th element is a result tag
  - `[:cyc n]`           delay `n` bus cycles
  - `[:ms n]`            host sleep `n` ms (executor adds `ms-margin`)
  - `[:expect v]`        previous `:r` must return `v`

  The `io` map holds:

  - `:write-batch!` `(fn [writes])`, `writes` = `[[addr val cyc] ...]`
  - `:read!`        `(fn [addr cyc])` -> 0..255, nil on timeout
  - `:flush!`       `(fn [])`
  - `:sleep-ms!`    `(fn [ms])`
  - `:delay!`       `(fn [cycles])`, required only when a plan has `:cyc`"
  (:import
   [java.util.concurrent.locks ReentrantLock]))

;;; Constants

(def max-batch
  "Cap cycled writes per 64 byte packet."
  15)

(def ms-margin
  "Add milliseconds to every `:ms` step."
  5)

(def clone-chips
  "List the chip keys raw bus sequences may talk to."
  #{:skpico :armsid :arm2sid :fpgasid :pdsid :backsid :sidemu :tesid})

(def type-only-chips
  "List the chip keys without a bus config whose SID type the firmware
  clone commands still set. None at the moment."
  #{})

(def ^:private valid-bases #{0x00 0x20 0x40 0x60})

;;; Addressing

(defn abs-addr
  "Return the bus register of chip base `base` plus register offset `off`.
  Throw `ex-info` when `base` is not a SID slot address or `off` is not 0..$1F."
  [base off]
  (when-not (contains? valid-bases base)
    (throw (ex-info (format "bad chip base %s" (pr-str base)) {:base base})))
  (when-not (and (integer? off) (<= 0 off 0x1F))
    (throw (ex-info (format "bad register offset %s" (pr-str off)) {:off off})))
  (+ base off))

;;; Plan model

(defn plan
  "Build a plan map from step vectors. `exit` and `body` default to empty."
  ([body] (plan [] body []))
  ([enter body exit] {:enter (vec enter) :body (vec body) :exit (vec exit)}))

(defn- byte? [v] (and (integer? v) (<= 0 v 0xFF)))
(defn- word? [v] (and (integer? v) (<= 0 v 0xFFFF)))

(defn step-error
  "Return a message when `step` is malformed, else nil."
  [step]
  (let [[kind a b c] (when (vector? step) step)
        n            (count step)]
    (case kind
      :w      (cond (not= n 4)                       "write needs [:w off val cyc]"
                    (not (and (integer? a) (<= 0 a 0x1F))) "write offset outside 0..$1F"
                    (not (byte? b))                  "write value outside 0..255"
                    (not (word? c))                  "write cycles outside 0..65535")
      :r      (cond (not (<= 3 n 4))                 "read needs [:r off cyc] or [:r off cyc tag]"
                    (not (and (integer? a) (<= 0 a 0x1F))) "read offset outside 0..$1F"
                    (not (word? b))                  "read cycles outside 0..65535")
      :cyc    (cond (not= n 2)                       "delay needs [:cyc n]"
                    (not (word? a))                  "delay outside 0..65535")
      :ms     (cond (not= n 2)                       "sleep needs [:ms n]"
                    (not (and (integer? a) (<= 0 a)))  "sleep must be >= 0")
      :expect (cond (not= n 2)                       "expect needs [:expect v]"
                    (not (byte? a))                  "expect value outside 0..255")
      "unknown step")))

(defn validate-plan
  "Return a message for the first malformed step of `plan`, else nil.
  An `:expect` must directly follow an `:r` of the same block."
  [{:keys [enter body exit] :as plan}]
  (or (when-not (map? plan) "plan is not a map")
      (some (fn [[stage steps]]
              (when (and (some? steps) (not (sequential? steps)))
                (format "%s is not a sequence" (name stage))))
            [[:enter enter] [:body body] [:exit exit]])
      (some (fn [[stage steps]]
              (some (fn [[i [prev step]]]
                      (or (when-let [e (step-error step)]
                            (format "%s step %d %s: %s" (name stage) i (pr-str step) e))
                          (when (and (= :expect (first step)) (not= :r (first prev)))
                            (format "%s step %d: expect without a read" (name stage) i))))
                    (map-indexed vector (partition 2 1 (cons nil steps)))))
            [[:enter enter] [:body body] [:exit exit]])))

(defn- plan-steps [{:keys [enter body exit]}] (concat enter body exit))

;;; Packet merging

(defn merge-writes
  "Pack `steps` into transport items with absolute addresses (base `base`,
  default 0). Consecutive `:w` steps become `[:batch [[addr val cyc] ...]]`,
  at most `max-batch` per item. Every other step breaks a run and passes
  through: `[:r addr cyc & tag]`, `[:cyc n]`, `[:ms n]`, `[:expect v]`."
  ([steps] (merge-writes steps 0))
  ([steps base]
   (let [emit (fn [out run]
                (into out (map (fn [part] [:batch (vec part)]))
                      (partition-all max-batch run)))
         [out run]
         (reduce
          (fn [[out run] step]
            (case (first step)
              :w (let [[_ off val cyc] step]
                   [out (conj run [(abs-addr base off) val cyc])])
              :r (let [[_ off cyc & more] step]
                   [(conj (emit out run) (into [:r (abs-addr base off) cyc] more)) []])
              [(conj (emit out run) (vec step)) []]))
          [[] []]
          steps)]
     (emit out run))))

;;; Gate

(def ^:private reason-texts
  {:ok                   "Ready"
   :no-chip              "No clone chip is configured in this socket"
   :real                 "A real SID is installed, nothing is sent to it"
   :unknown              "The chip in this socket is not identified"
   :redipsid             "RedipSID has no bus configuration"
   :unsupported-chip     "This chip has no bus configuration"
   :need-confirmation    "Confirm the socket change on the board first"
   :config-unacknowledged "The board waits for a config acknowledge"
   :mirrored             "Socket two mirrors socket one, bus access is refused"
   :socket-disabled      "The socket is disabled"
   :no-dualsid           "The socket is not in dual SID mode"
   :busy                 "Another bus session is running"})

(defn reason->text
  "Return the display text of gate or executor reason keyword `reason`."
  [reason]
  (get reason-texts reason (str "Refused: " (name (or reason :unknown)))))

(defn can-run?
  "Check whether a raw bus sequence may start. `m` is a flat map with
  `:chiptype`, `:need-confirmation`, `:config-unacknowledged`, `:mirrored`,
  optional `:enabled` and `:dualsid` (false refuses) and `:sid` (1 or 2).
  `:type-only` true also passes a chip of `type-only-chips`, for the firmware
  clone commands that need no bus config.
  Return `{:ok true :reason :ok}` or `{:ok false :reason kw}`."
  [m]
  (let [chip   (:chiptype m)
        reason (cond
                 (nil? chip)                      :no-chip
                 (= :real chip)                   :real
                 (= :unknown chip)                :unknown
                 (= :redipsid chip)               :redipsid
                 (not (or (contains? clone-chips chip)
                          (and (:type-only m) (contains? type-only-chips chip))))
                 :unsupported-chip
                 (:need-confirmation m)           :need-confirmation
                 (:config-unacknowledged m)       :config-unacknowledged
                 (:mirrored m)                    :mirrored
                 (false? (:enabled m))            :socket-disabled
                 (and (= 2 (:sid m)) (false? (:dualsid m))) :no-dualsid
                 :else                            :ok)]
    {:ok (= :ok reason) :reason reason}))

(defn gate-input
  "Flatten config map `config` for socket `socket-key` (`:socket-one` or
  `:socket-two`) and SID number `sid` (default 1) into a `can-run?` input."
  ([config socket-key] (gate-input config socket-key 1))
  ([config socket-key sid]
   (let [sock (get config socket-key)]
     {:chiptype           (:chiptype sock)
      :enabled            (:enabled sock)
      :dualsid            (:dualsid sock)
      :sid                sid
      :need-confirmation  (:need-confirmation config)
      :config-unacknowledged (:config-unacknowledged config)
      :mirrored           (:mirrored config)})))

;;; Lock

(defonce ^{:doc "Hold the global bus lock: one clone session at a time."}
  bus-lock
  (ReentrantLock.))

(defn busy?
  "Return true while any thread holds the bus lock."
  []
  (.isLocked ^ReentrantLock bus-lock))

(def ^:private busy-result
  {:ok false :error :busy :stage :lock :reads [] :by-tag {}})

;;; Executor

(defn- fail [msg data] (throw (ex-info msg data)))

(defn- exec-item!
  "Run one merged `item` against `io`, recording reads in the `run` atom."
  [io run opts item]
  (let [{:keys [write-batch! read! flush! sleep-ms! delay!]} io
        margin (get opts :ms-margin ms-margin)]
    (case (first item)
      :batch  (write-batch! (second item))
      :cyc    (delay! (second item))
      :ms     (do (flush!) (sleep-ms! (+ (long (second item)) (long margin))))
      :r      (let [[_ addr cyc tag] item
                    _ (flush!)
                    v (read! addr cyc)]
                (cond
                  (nil? v)
                  (fail (format "read timeout at $%02X" addr) {:addr addr})
                  (not (byte? v))
                  (fail (format "bad read value %s at $%02X" (pr-str v) addr) {:addr addr})
                  :else
                  (swap! run (fn [r]
                               (cond-> (assoc (update r :reads conj v) :last [addr v])
                                 (some? tag) (update :by-tag assoc tag v))))))
      :expect (let [[addr v] (:last @run)
                    want     (second item)]
                (when-not (= v want)
                  (fail (format "expect failed at $%02X: read %s, wanted $%02X"
                                (or addr 0) (if (nil? v) "nothing" (format "$%02X" v)) want)
                        {:addr addr :got v :want want}))))))

(defn- error-text [^Throwable t]
  (or (ex-message t) (str t)))

(defn- run-stage!
  "Run `steps` and stop at the first failure (throws)."
  [io run opts steps]
  (doseq [item (merge-writes steps (get opts :base 0))]
    (exec-item! io run opts item)))

(defn- run-exit!
  "Run every exit item, keep going after a failure. Return the error texts."
  [io run opts steps]
  (let [errors (atom [])
        note!  (fn [^Throwable t]
                 (when (instance? InterruptedException t) (swap! run assoc :interrupted true))
                 (swap! errors conj (error-text t)))]
    (try
      (doseq [item (merge-writes steps (get opts :base 0))]
        (try (exec-item! io run opts item)
             (catch Throwable t (note! t))))
      (catch Throwable t (note! t)))
    (try ((:flush! io))
         (catch Throwable t (note! t)))
    @errors))

(defn- setup-error
  "Return a message when `io`, `plan` or `opts` cannot run, else nil."
  [io plan opts]
  (or (some (fn [k] (when-not (fn? (get io k)) (format "io lacks %s" k)))
            [:write-batch! :read! :flush! :sleep-ms!])
      (when (and (some #(= :cyc (first %)) (plan-steps plan)) (not (fn? (:delay! io))))
        "io lacks :delay!")
      (when-not (contains? valid-bases (get opts :base 0))
        (format "bad chip base %s" (pr-str (:base opts))))
      (validate-plan plan)))

(defn- execute!
  "Run `plan` on `io` without taking the lock."
  [io plan opts]
  (if-let [e (setup-error io plan opts)]
    {:ok false :error e :stage :setup :reads [] :by-tag {}}
    (let [run   (atom {:reads [] :by-tag {} :last nil})
          err   (atom nil)
          exit-errors (atom [])]
      (try
        (try
          (swap! run assoc :stage :enter)
          (run-stage! io run opts (:enter plan))
          (swap! run assoc :stage :body)
          (run-stage! io run opts (:body plan))
          (catch Throwable t
            (when (instance? InterruptedException t) (swap! run assoc :interrupted true))
            (reset! err {:error (error-text t) :stage (:stage @run)}))
          (finally
            (reset! exit-errors (run-exit! io run opts (:exit plan)))))
        (finally
          (when (:interrupted @run) (.interrupt (Thread/currentThread)))))
      (let [{:keys [reads by-tag]} @run
            exit-errors @exit-errors
            e            @err]
        (cond
          (and (nil? e) (empty? exit-errors))
          {:ok true :reads reads :by-tag by-tag}

          e
          (cond-> (assoc e :ok false :reads reads :by-tag by-tag)
            (seq exit-errors) (assoc :exit-errors exit-errors))

          :else
          {:ok false :error (first exit-errors) :stage :exit
           :reads reads :by-tag by-tag :exit-errors exit-errors})))))

(defn run-plan!
  "Run `plan` on `io`, blocking until the global bus lock is free.
  Opts: `:base` chip base address (default 0), `:ms-margin` (default 5).
  The EXIT block always runs once any step was sent.
  Return `{:ok bool :reads [..] :by-tag {tag v}}`, plus `:error` (string)
  and `:stage` (`:enter` `:body` `:exit` `:setup`) on failure, and
  `:exit-errors` when the EXIT block failed as well. A call from a thread
  that holds the lock returns `{:ok false :error :busy}`."
  ([io plan] (run-plan! io plan {}))
  ([io plan opts]
   (let [^ReentrantLock lock bus-lock]
     (if (.isHeldByCurrentThread lock)
       busy-result
       (do (.lock lock)
           (try (execute! io plan opts)
                (finally (.unlock lock))))))))

(defn try-run-plan!
  "Like `run-plan!`, but return `{:ok false :error :busy}` at once when
  another session holds the bus lock."
  ([io plan] (try-run-plan! io plan {}))
  ([io plan opts]
   (let [^ReentrantLock lock bus-lock]
     (if (and (not (.isHeldByCurrentThread lock)) (.tryLock lock))
       (try (execute! io plan opts)
            (finally (.unlock lock)))
       busy-result))))
