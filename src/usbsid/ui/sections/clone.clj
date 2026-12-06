;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; clone.clj (Configtool)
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

(ns usbsid.ui.sections.clone
  "Shared section shell of the clone chips: safety text, gate notice, socket
  selector, per-SID type row, Sync button and a slot for chip settings"
  (:require
   [clojure.string :as string]
   [usbsid.config-model :as model]
   [usbsid.driver :as driver]
   [usbsid.sid.bus :as bus]
   [usbsid.state :as state]
   [usbsid.ui.widgets :as w]))


;;; Pure helpers: chips and sockets

(def shell-chips
  "Chip keys that use this shell for their nav section."
  #{:armsid :arm2sid :fpgasid :pdsid :skpico :backsid :sidemu :tesid})

(defn shell-chip?
  "True when `k` is a chip key shown through the clone shell."
  [k]
  (contains? shell-chips k))

(def socket-number
  "Socket key to a 1 based socket number of the clone commands."
  {:socket-one 1 :socket-two 2})

(def socket-label
  {:socket-one "One" :socket-two "Two"})

(def ^:private socket-chip
  {:socket-one :chipone :socket-two :chiptwo})

(def ^:private sid-key {1 :sid1 2 :sid2})

(defn chip-label
  "Display label of chip key `k`."
  [k]
  (or (:label (get model/chip-type-by-key k)) (some-> k name)))

(defn sockets-with-chip
  "Return the socket keys whose detected chip is `chip-key`."
  [connection chip-key]
  (vec (for [sk state/clone-socket-keys
             :when (= chip-key (get connection (socket-chip sk)))]
         sk)))

(defn selected-socket
  "Return socket key shown for `chip-key`: a stored selection when that
  socket still holds that chip, else a first socket holding it, else nil."
  [clone-ui connection chip-key]
  (let [sockets (sockets-with-chip connection chip-key)
        picked  (get-in clone-ui [:selected chip-key])]
    (if (some #{picked} sockets) picked (first sockets))))

(defn sids-of-socket
  "Return the SID numbers to show for `socket-key`: 1, plus 2 in dual mode."
  [config socket-key]
  (if (true? (get-in config [socket-key :dualsid])) [1 2] [1]))

(defn live-entry
  "Return the :clone-ui entry of `socket-key` unless it was built for another
  chip than `chip-key`."
  [clone-ui socket-key chip-key]
  (let [e (get clone-ui socket-key)]
    (when (and e (or (nil? (:chip e)) (= chip-key (:chip e))))
      e)))


;;; Pure helpers: gate

(def ^:private gate-texts
  {:disconnected  "Connect a board to use the clone chip controls."
   :no-clone-fw   "The firmware has no clone chip commands."
   :no-chip       "This is not a clone chip, no controls are shown."
   :no-chip-here  "No chip of this kind is detected in a socket."
   :chip-mismatch "The board reports another chip than the detected one."})

(defn reason-text
  "Return the display text of a gate reason keyword."
  [reason]
  (or (get gate-texts reason) (bus/reason->text reason)))

(defn pre-gate
  "Check what needs no board access. Return a reason keyword, nil when the
  chip `chip-key` in `socket-key` may be used. Keys of `m`: `:connection`,
  `:config`, `:chip-key`, `:socket-key`."
  [{:keys [connection config chip-key socket-key]}]
  (let [chip-gate (bus/can-run? {:chiptype chip-key :type-only true})]
    (cond
      (not= :connected (:status connection))
      :disconnected

      (not (:ok chip-gate))
      (:reason chip-gate)

      (not (model/supports? connection :clone))
      :no-clone-fw

      (not= chip-key (get-in config [socket-key :chiptype]))
      :no-chip-here

      :else
      (let [g (bus/can-run? (assoc (bus/gate-input config socket-key 1) :type-only true))]
        (when-not (:ok g) (:reason g))))))

(defn gate-view
  "Decide whether controls show. `m` holds all keys of `pre-gate` plus
  `:caps`, a capabilities map of SID 1 (nil until read), and `:cs2-text`,
  refusal text of an ARM2SID socket without a config endpoint (nil when
  a target can be configured). Return `{:ok bool :reason kw :text str}`. A
  readable CLONE_CAPS answer of another chip than `chip-key` refuses too."
  [{:keys [caps cs2-text] :as m}]
  (let [reason (or (pre-gate m)
                   (when (and (:ok caps) (not= (:chip-key m) (:chip caps)))
                     :chip-mismatch)
                   (when (seq cs2-text) :arm2sid-cs2))]
    {:ok     (nil? reason)
     :reason (or reason :ok)
     :text   (cond
               (= :arm2sid-cs2 reason) cs2-text
               reason                  (reason-text reason)
               :else                   "Ready")}))


;;; Pure helpers: caps, types and variants

(defn caps-usable?
  "True when `caps` is an answer with status OK and the SID_OK flag."
  [caps]
  (boolean (and (:ok caps) (contains? (:flags caps) :sid-ok))))

(defn caps->type-options
  "Return SID type combo items `{:key :label}` of `caps`, only types
  its type mask allows, in SIDType order. A missing or refused caps gives []."
  [caps]
  (if (:ok caps)
    (vec (for [k (:sid-types caps)
               :let [t (get model/sid-type-by-key k)]
               :when t]
           {:key k :label (:label t)}))
    []))

(def ^:private variant-names
  {[:skpico :mos8580 1] "8580 DigiBoost"
   [:sidemu :mos6581 1] "R2"
   [:sidemu :mos6581 2] "R3"
   [:sidemu :mos6581 3] "R4"
   [:sidemu :mos6581 4] "R4AR"
   [:sidemu :mos8580 1] "R5"})

(defn variant-label
  "Return the display label of variant `v` of SID type `type` on `chip`."
  [chip type v]
  (cond
    (zero? v)  "Chip default"
    (<= 5 v 7) (str "Custom " (- v 4))
    :else      (get variant-names [chip type v] (str "Variant " v))))

(defn- mask-bits [mask]
  (vec (for [b (range 8) :when (bit-test (long (or mask 0)) b)] b)))

(defn variant-options
  "Return variant combo items `{:key n :label str}` of `chip` and SID type
  `type` from the variant masks of `caps`."
  [chip type caps]
  (if-not (:ok caps)
    []
    (let [bits (case type
                 :mos8580 (mask-bits (:variants-8580 caps))
                 :mos6581 (mask-bits (:variants-6581 caps))
                 :fmopl   (mask-bits (:variants-fmopl caps))
                 [])]
      (mapv (fn [b] {:key b :label (variant-label chip type b)}) bits))))

(defn persistence-text
  "Return text of persistence class `p` of a chip."
  [p]
  (case p
    :volatile "Live only: reverts at power-off, Sync cannot store it"
    :auto     "Stored by the chip itself"
    :explicit "Stored in the chip flash by Sync"
    "Persistence unknown"))

(defn normalize-staged
  "Return `{:type k :variant n}` valid for `caps` from wish `staged`
  and `current` board SID type: an invalid type falls back to the current
  type, then a first option; an invalid variant to a first option (the
  default 0 when allowed). Nil when no type is allowed."
  [chip caps staged current]
  (let [types (mapv :key (caps->type-options caps))
        type  (cond
                (some #{(:type staged)} types) (:type staged)
                (some #{current} types)        current
                :else                          (first types))]
    (when type
      (let [vs      (mapv :key (variant-options chip type caps))
            variant (cond
                      (some #{(:variant staged)} vs) (:variant staged)
                      (some #{0} vs)                 0
                      :else                          (first vs))]
        {:type type :variant variant}))))

(defn label->key
  "Return `:key` of an item of `options` labelled `label`, nil if none."
  [options label]
  (:key (first (filter #(= label (:label %)) options))))

(defn button-enabled?
  "True when button `action` (`:refresh`, `:sync`, `:apply`) may be pressed.
  `ctx` holds `:gate` (a `gate-view` map), `:busy?` and for `:apply` also
  `:caps` and `:staged` (`{:type :variant}`). Nothing is enabled while busy."
  [action {:keys [gate busy? caps staged chip]}]
  (boolean
   (and (:ok gate)
        (not busy?)
        (case action
          (:refresh :sync) true
          :apply (and (caps-usable? caps)
                      (contains? (:flags caps) :set-type)
                      (some #{(:type staged)} (map :key (caps->type-options caps)))
                      (some #{(:variant staged)}
                            (map :key (variant-options chip (:type staged) caps))))
          false))))


;;; Pure helpers: results and texts

(defn set-type-outcome
  "Judge reply `r` of `driver/clone-set-sidtype!` for the requested SID
  type id `type-id`. Return `{:ok bool :text str}`. An OK status whose reply
  type differs from the request fails."
  [r type-id]
  (cond
    (not (map? r))
    {:ok false :text (driver/clone-status->text nil)}

    (not (:ok r))
    {:ok false :text (or (:message r) (driver/clone-status->text (:status r)))}

    (and (some? (:type r)) (not= type-id (:type r)))
    {:ok false :text (format "The chip reports SID type %s instead of %s"
                             (:type r) type-id)}

    :else
    {:ok true :text (str (or (:message r) "Applied")
                         (if (:persisted r) ", stored by the chip" ", live only"))}))

(defn sync-mask
  "Return the CLONE_SYNC socket mask of `socket-key`."
  [socket-key]
  (case socket-key :socket-one 1 :socket-two 2 0))

(def ^:private sync-labels
  ["Socket 1 SID 1" "Socket 1 SID 2" "Socket 2 SID 1" "Socket 2 SID 2"])

(defn sync-results-text
  "Return one line per SID for the CLONE_SYNC reply `r` of
  `driver/clone-sync!`. 0xFF reads Not selected."
  [r]
  (if-not (and (map? r) (seq (:statuses r)))
    (str "Sync failed: " (or (:message r) (driver/clone-status->text nil)))
    (string/join
     "\n"
     (map (fn [label st] (str label ": " (driver/clone-status->text st)))
          sync-labels (:statuses r)))))

(def no-readback-text
  (str "No readback: a type change is not verified, the board sends its "
       "SID type to the chip at boot."))

(def u64-fmopl-text
  "FMOpl is not available on Ultimate64 firmware.")

(defn u64-caps?
  "True when a capabilities map of `caps-by` ({sid caps}) reports Ultimate64
  firmware."
  [caps-by]
  (boolean (some #(contains? (:flags %) :skpico-u64) (vals caps-by))))

(defn u64-line?
  "True when :clone-ui entry `entry` shows Ultimate64 firmware: by a
  capabilities flag or by the line of a settings read. That flag stays clear
  until the board knows its line."
  [entry]
  (boolean (or (true? (:u64fw entry)) (u64-caps? (:caps entry)))))

(defn line-caps
  "Return `caps` with SID types that the firmware line offers: no FMOpl when
  `u64?`."
  [caps u64?]
  (if (and u64? (:ok caps))
    (update caps :sid-types #(vec (remove #{:fmopl} %)))
    caps))

(def sync-text
  (str "Sync writes the chip's current settings, including live changes, to "
       "the chip's flash (SKPico, SIDEmu). ARMSID, ARM2SID, FPGASID and TESID "
       "settings are never stored."))

(def safety-text
  (str "USBSID-Pico v1.5: these controls only talk to the clone chip in the "
       "socket. A real MOS 6581/8580 is never touched by this tool. Settings "
       "marked live revert at power-off. Changing flash settings wears the "
       "chip. Never run while a tune plays."))

(defn sync-confirm-text
  "Return the confirm dialog text of Sync for `chip-key`."
  [chip-key]
  (str "Sync pushes the SID types of the board to the chip.\n"
       sync-text "\n\n"
       (case chip-key
         (:skpico :sidemu)
         "This chip stores in flash: every sync writes flash and wears it."

         (:armsid :arm2sid :fpgasid)
         "This chip stores nothing: its settings revert at power-off."

         :backsid
         "BackSID stores its type by itself."

         :tesid
         "TESID stores nothing: the board sends its SID type at boot."

         :pdsid
         "PDsid has no save operation."

         "")
       "\n\nNever run while a tune plays. Continue?"))

(def refresh-hover
  "Read the capabilities of the chip again.")

(def apply-hover
  (str "Set the SID type of the chip. The firmware checks the chip, "
       "verifies the readback and restores the old type on a mismatch. "
       "The board config follows."))

(def sync-hover
  (str "Push the SID types of the board to the chip. " sync-text))


;;; Section

(def ^:private label-col-width
  "Fixed label column width of socket and SID rows."
  200)

(defn- clone-row
  "Label column + widget row; `label` is a string or a node map."
  [label widget]
  {:fx/type     :h-box
   :style-class "c64-hbox"
   :spacing     6
   :children
   [{:fx/type     :v-box
     :min-width   label-col-width
     :pref-width  label-col-width
     :max-width   label-col-width
     :children    [(if (string? label)
                     {:fx/type     :label
                      :text        label
                      :style-class "c64-label"
                      :wrap-text   false}
                     label)]}
    widget]})

(defn- sid-row
  "One per-SID block: type combo, variant combo, APPLY and status lines."
  [{:keys [chip-key socket-key sid caps staged gate busy? config sid-msg hover-popup]}]
  (let [types   (caps->type-options caps)
        vars    (variant-options chip-key (:type staged) caps)
        usable? (and (caps-usable? caps) (contains? (:flags caps) :set-type))
        off?    (or busy? (not (:ok gate)) (not usable?))
        current (get-in config [socket-key (sid-key sid) :type])
        ev      {:socket socket-key :sid sid :section chip-key}
        line    (cond
                  (nil? caps)        "Capabilities not read yet."
                  (not (:ok caps))   (driver/clone-status->text (:status caps))
                  (not usable?)      "The chip cannot change this SID type."
                  (not (contains? (:flags caps) :read-type))
                  (str (persistence-text (:persistence caps)) ". " no-readback-text)
                  :else              (persistence-text (:persistence caps)))]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     4
     :children
     (cond->
      [(clone-row
        {:fx/type  :v-box
         :spacing  2
         :children
         [{:fx/type     :label
           :text        (format "SID %d type" sid)
           :style-class "c64-label"
           :wrap-text   false}
          (w/c64-label (str "Board: " (or (get-in model/sid-type-by-key [current :label]) "?"))
                       {:style-class ["c64-label-dim" "c64-text-wrap"]})]}
        {:fx/type     :h-box
         :style-class "c64-hbox"
         :spacing     6
         :children
         [(w/c64-combo types (:type staged)
                       (assoc ev :event/type :clone-stage-type)
                       :disabled off?)
          (w/c64-combo vars (:variant staged)
                       (assoc ev :event/type :clone-stage-variant)
                       :disabled (or off? (<= (count vars) 1)))
          (w/c64-hover-button hover-popup [:clone chip-key sid :apply] apply-hover
                              "APPLY" (assoc ev :event/type :clone-set-type)
                              {:disabled (not (button-enabled?
                                               :apply {:gate gate :busy? busy? :caps caps
                                                       :staged staged :chip chip-key}))
                               :style-class "c64-button-primary"})]})
       (w/c64-label line {:style-class ["c64-label-dim" "c64-text-wrap"]})]
       (seq sid-msg)
       (conj (w/c64-label sid-msg {:style-class ["c64-label" "c64-text-wrap"]})))}))

(defn clone-section
  "Shell of a clone chip section for `chip-key`. Keys of the argument map:
  `:chip-key`, `:config`, `:connection`, `:clone-ui` and `:hover-popup`.
  `:settings-view` (nil by default) is a fn of a map `{:chip-key :socket-key
  :entry :config :connection :hover-popup :busy? :gate}` returning a node
  of chip settings, shown below a Sync row when the gate is open."
  [{:keys [chip-key config connection clone-ui hover-popup settings-view]}]
  (let [sockets    (sockets-with-chip connection chip-key)
        socket-key (selected-socket clone-ui connection chip-key)
        entry      (live-entry clone-ui socket-key chip-key)
        busy?      (state/clone-busy? clone-ui)
        caps-by    (:caps entry)
        u64?       (u64-line? entry)
        gate       (gate-view {:connection connection :config config
                               :chip-key chip-key :socket-key socket-key
                               :caps (get caps-by 1) :cs2-text (:cs2-text entry)})
        ev         {:socket socket-key :section chip-key}
        socket-row (clone-row
                    "Select socket"
                    (w/c64-combo (mapv (fn [sk] {:key sk :label (socket-label sk)}) sockets)
                                 socket-key
                                 {:event/type :clone-select-socket
                                  :section    chip-key}
                                 :disabled (or busy? (<= (count sockets) 1))))
        ctx        {:chip-key chip-key :socket-key socket-key :entry entry
                    :config config :connection connection
                    :hover-popup hover-popup :busy? busy? :gate gate}]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :padding     {:top 8 :right 8 :bottom 8 :left 8}
     :children
     (cond->
      [(w/c64-header (str (string/upper-case (str (chip-label chip-key))) " CLONE CHIP"))
       (w/c64-desc safety-text)]
       (not (:ok gate))
       (conj (w/c64-separator)
             (w/c64-label (:text gate) {:style-class ["c64-warning-text" "c64-text-wrap"]}))
       ;; Keep the socket selector to leave a socket without a config endpoint
       (= :arm2sid-cs2 (:reason gate))
       (conj socket-row)
       (:ok gate)
       (into
        (concat
         [(w/c64-separator)
          socket-row]
         (for [sid (sids-of-socket config socket-key)
               :let [caps (line-caps (get caps-by sid) u64?)]]
           (sid-row {:chip-key chip-key :socket-key socket-key :sid sid
                     :caps caps
                     :staged (normalize-staged
                              chip-key caps (get-in entry [:type-staged sid])
                              (get-in config [socket-key (sid-key sid) :type]))
                     :gate gate :busy? busy? :config config
                     :sid-msg (get-in entry [:sid-msgs sid])
                     :hover-popup hover-popup}))
         (when u64?
           [(w/c64-label u64-fmopl-text {:style-class ["c64-label-dim" "c64-text-wrap"]})])
         [(w/c64-separator)
          (w/c64-desc sync-text)
          {:fx/type     :h-box
           :style-class "c64-hbox"
           :spacing     6
           :children
           [(w/c64-hover-button hover-popup [:clone chip-key :sync] sync-hover
                                "SYNC CHIPS TO BOARD" (assoc ev :event/type :clone-sync)
                                {:disabled (not (button-enabled?
                                                 :sync {:gate gate :busy? busy?}))
                                 :style-class "c64-button-danger"})
            (w/c64-hover-button hover-popup [:clone chip-key :refresh] refresh-hover
                                "REFRESH" (assoc ev :event/type :clone-refresh)
                                {:disabled (not (button-enabled?
                                                 :refresh {:gate gate :busy? busy?}))})]}]
         (when busy?
           [{:fx/type :progress-bar :progress -1.0 :pref-width 240}])
         [(w/c64-label (or (:msg entry) "") {:style-class ["c64-label-dim" "c64-text-wrap"]})]
         (when-let [v (and settings-view (settings-view ctx))]
           [(w/c64-separator) v]))))}))
