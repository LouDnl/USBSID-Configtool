;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; armsid_plan.clj (Configtool)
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


(ns usbsid.sid.armsid-plan
  "ARMSID and ARM2SID settings as `usbsid.sid.bus` plans: item table, filter
  encoding, read and write plans. Pure, no driver, no JavaFX.

  Both chips take identical commands, ARM2SID at the SID address of each
  channel. Config mode opens with the letters `S I D` and an identity check
  (`N O`), and every plan ends with `$1d=$00`. A command is an argument in
  `$1f` followed by the command letter in `$1e`. A filter write sends all
  four items plus the RAM save `$C0`. The flash save (`$CF`) and type
  command are never built and `check-plan` refuses them.

  ARM2SID emulation mode and address map are read only, queried through SID 1
  with command `M` and argument `M`, `X`, `L` or `H`. Any other argument
  under command `M` writes the memory map and `check-plan` refuses it. The
  address map shows a vendor configurator view of its emulation mode and
  pin connection, `memory-note` names stored values."
  (:require
   [clojure.string :as string]
   [usbsid.sid.items :as items]))


;;; Item table

(def ^:private strength-labels
  ["Follin-" "Follin" "Follin+" "Galway-" "Galway" "Galway+" "Average-"
   "Average" "Average+" "Strong-" "Strong" "Strong+" "Extreme-" "Extreme"
   "Extreme+"])

(def items
  "List the settings of one SID or channel. Filter items hold `:item` (order
  on wire), `:add` (value offset), `:base` (argument bits) and
  `:repair` (writable while a stored value is outside the range)."
  [{:id :type :label "Fundamental mode" :kind :enum :range [0 1]
    :labels ["6581" "8580"] :ro true}
   {:id :strength-6581 :label "6581 filter strength" :kind :enum :range [0 14]
    :labels strength-labels :item 0 :add 7 :base 0x80 :repair true}
   {:id :lowest-6581 :label "6581 lowest filter freq" :kind :enum :range [0 2]
    :labels ["150 Hz" "215 Hz" "310 Hz"] :item 1 :add 1 :base 0x90 :repair true}
   {:id :central-8580 :label "8580 central filter freq" :kind :enum :range [0 6]
    :labels ["12 kHz" "10 kHz" "8 kHz" "6 kHz" "5 kHz" "4 kHz" "3 kHz"]
    :item 2 :add 3 :base 0xA0 :repair true}
   {:id :lowest-8580 :label "8580 lowest filter freq" :kind :enum :range [0 6]
    :labels ["30 Hz" "~45 Hz" "~70 Hz" "100 Hz" "~150 Hz" "~220 Hz" "330 Hz"]
    :item 3 :add 3 :base 0xB0 :repair true}
   {:id :fw-version :label "Firmware version" :kind :text :ro true}])

(def filter-items
  "List the four filter items in wire order."
  (vec (sort-by :item (filter :item items))))

(def ^:private map-labels ["None" "SID L" "SID R" "SFX" "SID M"])

(def memory-items
  "List read only ARM2SID memory map settings. `:query` names the reply
  pair, `:byte` its byte (0 or 1), `:mask` and `:shift` its value bits."
  (into
   [{:id :emulation :label "Emulation mode" :query :m :byte 0 :mask 0x03 :shift 0
     :labels ["SID" "SFX" "SFX+SID"]}
    {:id :ntsc-fm-ref :label "FM frequency reference" :query :m :byte 0
     :mask 0x04 :shift 2 :labels ["PAL" "NTSC"]}
    {:id :downmix :label "Down-mix to mono" :query :x :byte 0 :mask 0x01 :shift 0
     :labels ["Off" "On"]}
    {:id :connection :label "Pin connection" :query :x :byte 1 :mask 0x01 :shift 0
     :labels ["Wire" "Socket"]}]
   (map-indexed
    (fn [n address]
      {:id     (keyword (str "map" n))
       :label  (format "map%d $%s" n address)
       :slot   n
       :query  (if (< n 4) :l :h)
       :byte   (mod (quot n 2) 2)
       :mask   (if (even? n) 0x0F 0xF0)
       :shift  (if (even? n) 0 4)
       :labels map-labels})
    ["D400" "D420" "D500" "D520" "DE00" "DE20" "DF00" "DF20"])))


;;; Encode and decode

(defn encode-filter
  "Return the argument byte of value `v` of filter item number `n` (0..3)."
  [n v]
  (let [{:keys [add base]} (nth filter-items n)]
    (bit-or (bit-and (- v add) 15) base)))

(defn decode-filter
  "Return value of filter item number `n` from query bytes `p` and
  `q`, nil when it is outside the item range."
  [n p q]
  (let [{:keys [add] [_ hi] :range} (nth filter-items n)
        byte   (if (< n 2) p q)
        nibble (if (even? n) (bit-shift-right byte 4) (bit-and byte 15))
        v      (bit-and (+ nibble add) 15)]
    (when (<= v hi) v)))

(defn- middle
  "Return middle value of filter item `item`, shown by the vendor
  configurator for a nibble outside its range."
  [{[_ hi] :range}]
  (quot hi 2))

(defn values
  "Return the value map of register image `image` ({`:type` `:p` `:q`
  `:major` `:minor`}). A byte the chip state does not explain is left out,
  `filter-note` names a filter item outside its range."
  [{:keys [type p q major minor]}]
  (cond-> (if (and p q)
            (into {} (keep (fn [{:keys [id item]}]
                             (when-some [v (decode-filter item p q)] [id v])))
                  filter-items)
            {})
    (#{0x36 0x38} type) (assoc :type (if (= 0x36 type) 0 1))
    (and major minor)   (assoc :fw-version (format "%d.%d" major minor))))

(defn filter-note
  "Return a note naming filter items of `image` stored outside their
  range with values that the vendor configurator shows, nil when there is none."
  [{:keys [p q]}]
  (when (and p q)
    (when-let [parts (seq (for [{:keys [item label labels] :as it} filter-items
                                :when (nil? (decode-filter item p q))
                                :let [byte   (if (< item 2) p q)
                                      nibble (if (even? item)
                                               (bit-shift-right byte 4)
                                               (bit-and byte 15))]]
                            (format (str "%s stores nibble $%X (signed %+d) outside its range "
                                         "%+d..%+d, the vendor configurator shows %s")
                                    label nibble (if (< nibble 8) nibble (- nibble 16))
                                    (- (:add it)) (:add it)
                                    (nth labels (middle it)))))]
      (string/join "; " parts))))


;;; ARM2SID memory map decode

(def ^:private reply-e 0x45)
(def ^:private reply-r 0x52)

(def ^:private map-none 0)
(def ^:private map-sidl 1)
(def ^:private map-sidr 2)
(def ^:private map-sfx 3)
(def ^:private map-sidm 4)

(def ^:private emu-sid 0)
(def ^:private emu-sfx 1)
(def ^:private emu-both 2)

(defn- error-reply?
  "True for an error reply of memory query `query`: `E` in a first byte of
  query `:m`, `E R` for the others."
  [query [p q]]
  (and (= reply-e p) (or (= :m query) (= reply-r q))))

(defn- memory-value
  "Return value of memory item `item` in register image `image`, nil
  without a reply, on an error reply or outside the labels."
  [{:keys [mem]} {:keys [id query mask shift labels] n :byte}]
  (when-let [reply (get mem query)]
    (when-not (error-reply? query reply)
      (let [v (bit-shift-right (bit-and (nth reply n) mask) shift)
            ;; emulation mode 3 reads as SFX
            v (if (and (= :emulation id) (= 3 v)) 1 v)]
        (when (< v (count labels)) v)))))

(defn- stored-map
  "Return the stored nibble of map item `item` in `image`, nil without a reply
  or on an error reply."
  [{:keys [mem]} {:keys [query mask shift] n :byte}]
  (when-let [reply (get mem query)]
    (when-not (error-reply? query reply)
      (bit-shift-right (bit-and (nth reply n) mask) shift))))

(declare emulation-mode)

(defn- connection-value [image]
  (memory-value image (items/item memory-items :connection)))

(defn- sid-slots
  "Return number of SID slots of pin connection `socket`, any slots above
  are sfx slots."
  [socket]
  (if (= 1 socket) 4 6))

(defn shown-map
  "Return a map value that the vendor configurator shows for map item `item` in
  `image`, from pin connection, emulation mode and stored nibble.
  Nil for another item or a missing value."
  [image {:keys [slot] :as item}]
  (let [stored (when slot (stored-map image item))
        emu    (emulation-mode image)
        socket (connection-value image)]
    (when (and stored emu socket)
      (let [n (sid-slots socket)]
        (cond
          ;; Show none for the slots without a pin on socket
          (and (= 1 socket) (pos? (bit-and slot 3)))  map-none
          (and (= emu-both emu) (< slot n))            (if (zero? slot) map-sidl map-none)
          (and (not= emu-sid emu) (>= slot n))         map-sfx
          ;; Show sid-l for $D400 storing sid-r or sid-m outside mode sid
          (and (zero? slot) (not= emu-sid emu)
               (#{map-sidr map-sidm} stored))          map-sidl
          (<= stored map-sidm)                         stored
          :else                                        map-none)))))

(defn- dimmed?
  "True for a memory item that the vendor configurator dims in an emulation mode
  of `image`."
  [image {:keys [id slot] :as item}]
  (let [emu    (emulation-mode image)
        socket (connection-value image)]
    (boolean
     (cond
       (nil? emu)            false
       (= :ntsc-fm-ref id)   (= emu-sid emu)
       (= :downmix id)       (and (= emu-sfx emu) (some? (memory-value image item)))
       (and slot (= emu-sfx emu) socket (shown-map image item))
       (and (< slot (sid-slots socket))
            (not (and (= 1 socket) (pos? (bit-and slot 3)))))
       :else                 false))))

(defn- memory-text
  "Return the display text of memory item `item` in `image`. A map slot shows
  a vendor configurator view when emulation mode and pin connection
  are known. An unexplained reply shows the nibble of a map slot, a byte of
  an error reply."
  [{:keys [mem] :as image} {:keys [query mask shift labels] n :byte :as item}]
  (if-let [v (or (shown-map image item) (memory-value image item))]
    (nth labels v)
    (let [reply (get mem query)
          byte  (nth reply n)]
      (format "unknown($%02X)"
              (if (error-reply? query reply)
                byte
                (bit-shift-right (bit-and byte mask) shift))))))

(def ^:private socket-labels
  "Row labels of the two map slots of pin connection `socket`."
  {:map0 "SID/1 (map0)" :map4 "SID/2 (map4)"})

(defn memory-rows
  "Return `[{:id :label :text} ...]` of the memory map settings read into
  `image`, empty without a memory reply. Pin connection `socket` lists two
  sockets in place of the eight C64 addresses."
  [{:keys [mem] :as image}]
  (let [socket? (= 1 (connection-value image))]
    (vec (for [{:keys [id label query slot] :as item} memory-items
               :when (and (get mem query)
                          (or (not socket?) (nil? slot) (socket-labels id)))]
           {:id    id
            :label (or (when socket? (socket-labels id)) label)
            :text  (memory-text image item)}))))

(defn emulation-mode
  "Return the emulation mode of `image` (0 SID, 1 SFX, 2 SFX+SID), nil when
  unknown."
  [image]
  (memory-value image (items/item memory-items :emulation)))

(def ^:private mode-names ["sid" "sfx" "sfx+sid"])
(def ^:private map-names ["none" "sid-l" "sid-r" "sfx" "sid-m"])
(def ^:private connection-names ["wire" "socket"])

(defn memory-note
  "Return a note on a memory map of `image`, nil when there is none:
  map slots storing another value than a vendor configurator shows, and
  settings it dims in an emulation mode."
  [image]
  (let [mode    (emulation-mode image)
        socket  (connection-value image)
        stored  (for [{:keys [id] :as item} memory-items
                      :let [shown (shown-map image item)
                            v     (when shown (stored-map image item))]
                      :when (and shown (not= shown v))]
                  (str (name id) "="
                       (if (< v (count map-names)) (nth map-names v) (format "$%02X" v))))
        dimmed  (for [{:keys [id] :as item} memory-items
                      :when (dimmed? image item)]
                  (name id))
        parts   (cond-> []
                  (seq stored)
                  (conj (format (str "the chip stores %s, the values above are the vendor "
                                     "configurator view of emulation mode %s on pin "
                                     "connection %s")
                                (string/join " " stored) (nth mode-names mode)
                                (nth connection-names socket)))
                  (seq dimmed)
                  (conj (format "unused in emulation mode %s: %s"
                                (nth mode-names mode) (string/join " " dimmed))))]
    (when (seq parts) (string/join "; " parts))))

(defn right-channel-text
  "Return text for a silent SID 2 channel in emulation mode of a SID
  1 image `left`, nil in SID mode or when unknown. On pin connection socket
  that text names the vendor view of SID/1 (map0) and SID/2 (map4)."
  [left]
  (let [mode   (emulation-mode left)
        socket (connection-value left)
        sid1   (shown-map left (items/item memory-items :map0))
        sid2   (shown-map left (items/item memory-items :map4))]
    (when (and mode (pos? mode))
      (if (and (= 1 socket) sid1 sid2)
        (format (str "ARM2SID emulation mode reads %s on pin connection socket: the "
                     "vendor configurator shows SID/1 (map0) %s and SID/2 (map4) %s, "
                     "SID/2 is the other socket and SID 2 of this socket has no SID, "
                     "this session wrote nothing. Use SID 1")
                (nth mode-names mode) (nth map-names sid1) (nth map-names sid2))
        (format (str "ARM2SID emulation mode reads %s: no SID answers on the SID 2 "
                     "(right) channel in this mode, this session wrote nothing. "
                     "Use SID 1")
                (nth mode-names mode))))))

(def ^:private slot-count 8)

(def ^:private cs2-first-slot
  "First map slot behind CS2 (the IO line on pin connection wire),
  slots below sit behind CS1."
  4)

(defn- slot-role
  "Return the role of map slot `slot` in `image` in `map-names` order: none
  for a dimmed slot, nil without a value."
  [image slot]
  (let [item (items/item memory-items (keyword (str "map" slot)))]
    (if (dimmed? image item) map-none (shown-map image item))))

(defn cs2-roles
  "Return `{role [slot ...]}` of SID and SFX roles that a map in `image`
  places behind CS2, empty when none or when the map is unknown."
  [image]
  (if (and (emulation-mode image) (connection-value image))
    (reduce (fn [m slot]
              (let [role (slot-role image slot)]
                (cond-> m (and role (pos? role)) (update role (fnil conj []) slot))))
            (sorted-map)
            (range cs2-first-slot slot-count))
    {}))

(defn cs2-refusal
  "Return refusal text of target SID `sid` of socket `socket` (1 or 2)
  when the map in SID 1 image `image` places a role behind CS2 and its
  target has no config endpoint, else nil. Socket 2 and a SID 2 of socket 1
  without a SID role in map1 have none, SID 1 of socket 1 sits on CS1."
  [image socket sid]
  (let [roles (cs2-roles image)]
    (when (and (seq roles)
               (or (= 2 socket)
                   (and (= 1 socket) (= 2 sid)
                        (not (#{map-sidl map-sidr map-sidm} (slot-role image 1))))))
      (format (str "ARM2SID socket %d%s has no config endpoint: the map read through socket 1 "
                   "SID 1 (pin connection %s, emulation mode %s) places %s on CS2, the chip "
                   "select of the second socket, and an adapter in socket 2 carries only CS2 "
                   "and an address. Configure the chip through socket 1 SID 1, nothing was "
                   "written")
              socket (if (= 1 socket) " SID 2" "")
              (nth connection-names (connection-value image))
              (nth mode-names (emulation-mode image))
              (string/join ", " (for [[role slots] roles]
                                  (format "%s (%s)" (nth map-names role)
                                          (string/join ", " (map #(str "map" %) slots)))))))))

(defn identity-failed?
  "True when plan result `r` failed the identity check of config mode."
  [{:keys [ok stage error]}]
  (boolean (and (not ok) (= :enter stage)
                (string? error) (string/includes? error "expect failed"))))


;;; Plan guard

(def exit-steps
  "Leave config mode."
  [[:w 0x1D 0x00 6]])

(def ^:private cmd-set 0x45)
(def ^:private cmd-query 0x49)
(def ^:private cmd-memory 0x4D)
(def ^:private ram-save 0xC0)

(def ^:private q-type 0x46)
(def ^:private q-filter 0x48)
(def ^:private q-version 0x56)

(def ^:private memory-queries
  "Memory map queries as `[query argument]` in send order."
  [[:m 0x4D] [:x 0x58] [:l 0x4C] [:h 0x48]])

(def ^:private memory-args (into #{} (map second) memory-queries))

(defn- settable-arg? [a]
  (boolean (and a (or (<= 0x80 a 0xBF) (= ram-save a)))))

(defn check-plan
  "Return a refusal message when `plan` could leave the whitelist of `chip`
  (default `:armsid`), else nil. `$1d` takes a first enter letter or 0,
  `$1f` a query, a filter item or the RAM save. The query command takes no
  argument or a type, filter or version query, a set command needs a filter
  item or a RAM save as its last argument. Only `:arm2sid` may send the
  memory map command, after a memory query argument, and while it is selected
  `$1f` takes memory query arguments only."
  ([plan] (check-plan plan :armsid))
  ([{:keys [enter body exit]} chip]
   (if (not= exit-steps (vec exit))
     "refused: the plan has no exit block"
     (let [memory (if (= :arm2sid chip) memory-args #{})]
       (loop [[[kind off v :as step] & more] (concat enter body), arg nil, cmd nil]
         (cond
           (nil? step)    nil
           (not= :w kind) (recur more arg cmd)
           (and (= 0x1D off) (#{0x53 0x00} v)) (recur more arg cmd)
           (and (= 0x1E off) (= cmd-query v)
                (contains? #{nil q-type q-filter q-version} arg)) (recur more arg v)
           (and (= 0x1E off) (= cmd-set v) (settable-arg? arg)) (recur more arg v)
           (and (= 0x1E off) (= cmd-memory v) (contains? memory arg)) (recur more arg v)
           (and (= 0x1F off) (= cmd-memory cmd) (not (contains? memory v)))
           (format "refused: argument $%02X while the memory map command is selected" v)
           (and (= 0x1F off) (or (#{0x44 q-type q-filter q-version} v)
                                 (contains? memory v)
                                 (settable-arg? v)))
           (recur more v cmd)
           :else (format "refused: write $%02X = $%02X is outside the whitelist" off v)))))))

(defn- checked
  ([plan] (checked plan :armsid))
  ([plan chip]
   (when-let [m (check-plan plan chip)] (items/refuse! m :whitelist))
   plan))


;;; Blocks

(def ^:private id-steps
  "Enter config mode and check the identity `N O`."
  [[:w 0x1D 0x53 6] [:w 0x1E 0x49 6] [:w 0x1F 0x44 6] [:ms 10]
   [:r 0x1B 4] [:expect 0x4E]
   [:r 0x1C 4] [:expect 0x4F]])

(defn- query-steps [arg wait]
  [[:w 0x1F arg 6] [:w 0x1E cmd-query 6] [:ms wait]])

(defn- set-steps [arg]
  [[:w 0x1F arg 6] [:w 0x1E cmd-set 6] [:ms 10]])


;;; Read

(defn- memory-steps
  "Return the steps of memory query `query` with argument `arg`, replies tagged
  `[:mem query :p]` and `[:mem query :q]`."
  [[query arg]]
  (cond-> [[:w 0x1F arg 6] [:w 0x1E cmd-memory 6] [:ms 1]
           [:r 0x1B 4 [:mem query :p]] [:r 0x1C 4 [:mem query :q]]]
    (#{:x :l} query) (conj [:ms 10])))

(defn read-plan
  "Return a plan that queries mode (tag `:type`), filter bytes (tags
  `:p` `:q`) and the firmware version (tags `:major` `:minor`). For
  `:arm2sid` SID 1 the memory map queries follow all other queries."
  ([] (read-plan :armsid 1))
  ([chip sid]
   (checked {:enter id-steps
             :body  (vec (concat (query-steps q-type 2)
                                 [[:r 0x1B 4 :type]]
                                 (query-steps q-filter 10)
                                 [[:r 0x1B 4 :p] [:r 0x1C 4 :q]]
                                 (query-steps q-version 2)
                                 [[:r 0x1B 4 :major] [:r 0x1C 4 :minor]]
                                 (when (and (= :arm2sid chip) (= 1 sid))
                                   (mapcat memory-steps memory-queries))))
             :exit  exit-steps}
            chip)))

(defn emulation-plan
  "Return an ARM2SID plan that queries emulation mode, pin connection
  and the address map through SID 1."
  []
  (checked {:enter id-steps
            :body  (vec (mapcat memory-steps memory-queries))
            :exit  exit-steps}
           :arm2sid))

(defn- memory-replies
  "Return `{query [p q]}` of the complete memory replies in `by-tag`."
  [by-tag]
  (into {} (keep (fn [[query _]]
                   (let [p (get by-tag [:mem query :p])
                         q (get by-tag [:mem query :q])]
                     (when (and p q) [query [p q]]))))
        memory-queries))

(defn decode-memory
  "Return image `{:mem replies}` of the `by-tag` map of a plan result."
  [by-tag]
  {:mem (memory-replies by-tag)})

(defn decode-read
  "Decode the `by-tag` map of a `read-plan` result. Return `{:image m}`, memory
  replies under `:mem`, or `{:error text}` on a missing read."
  [by-tag]
  (let [ks  [:type :p :q :major :minor]
        mem (memory-replies by-tag)]
    (if (every? #(get by-tag %) ks)
      {:image (cond-> (select-keys by-tag ks)
                (seq mem) (assoc :mem mem))}
      {:error "incomplete reply"})))


;;; Write

(defn- planned-values
  "Return the four filter values after `wishes` on top of image `old`. A
  wish replaces an item stored outside its range. Throw a refusal when the
  current filter bytes are missing or an item outside its range is not
  replaced."
  [{:keys [p q]} wishes]
  (let [current (when (and p q) (mapv #(decode-filter % p q) (range 4)))
        values  (when current
                  (reduce (fn [vs [id v]] (assoc vs (:item (items/item items id)) v))
                          current wishes))]
    (when-not (and values (every? some? values))
      (items/refuse! "the filter state of the chip is not understood, nothing written"
                     :no-old))
    values))

(defn write-plan
  "Return a plan that writes filter items `wishes` ({item-id value}) on
  top of register image `old`. The plan guards its filter bytes with an
  `:expect` of old ones, sends all four items and a RAM save, then
  queries that filter again (tags `[:post :p]` `[:post :q]`). Throw `ex-info`
  (`:refused true`) for anything not allowed."
  [old wishes]
  (items/check-values! items wishes)
  (let [vs (planned-values old wishes)]
    (checked
     {:enter id-steps
      :body  (vec (concat (query-steps q-filter 10)
                          [[:r 0x1B 4] [:expect (:p old)]
                           [:r 0x1C 4] [:expect (:q old)]]
                          (mapcat (fn [n v] (set-steps (encode-filter n v))) (range) vs)
                          (set-steps ram-save)
                          (query-steps q-filter 10)
                          [[:r 0x1B 4 [:post :p]] [:r 0x1C 4 [:post :q]]]))
      :exit  exit-steps})))

(defn try-write-plan
  "Like `write-plan`, return `{:plan p :want values}` or `{:error msg}`."
  [old wishes]
  (try {:plan (write-plan old wishes)
        :want (planned-values old wishes)}
       (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))

(defn verify-write
  "Compare filter readback in `by-tag` with the four values `want`.
  Return `{:ok bool :after image :mismatches [text ...]}`, `:after` being
  `old` with the bytes read back."
  [old by-tag want]
  (let [p (get by-tag [:post :p])
        q (get by-tag [:post :q])
        mm (vec (for [[n {:keys [id label]} w] (map vector (range) filter-items want)
                      :let [got (when (and p q) (decode-filter n p q))]
                      :when (not= w got)]
                  (format "%s wrote %s, read %s" label
                          (items/value-label items id w)
                          (items/value-label items id got))))]
    {:ok         (empty? mm)
     :after      (cond-> old (and p q) (assoc :p p :q q))
     :mismatches mm}))
