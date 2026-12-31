;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; events.clj (Configtool)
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

(ns usbsid.events
  "It's a party up in here!"
  (:require
   [clojure.string :as string]
   [usbsid.boards :as boards]
   [usbsid.config-model :as model]
   [usbsid.state :as state]
   [usbsid.driver :as driver]
   [usbsid.ini-io :as ini-io]
   [usbsid.midi.patchio :as patchio]
   [usbsid.midi.session :as midi-session]
   [usbsid.net :as net]
   [usbsid.sid.armsid-plan :as arm-plan]
   [usbsid.sid.backsid-plan :as bs-plan]
   [usbsid.sid.fpgasid-plan :as fs-plan]
   [usbsid.sid.items :as items]
   [usbsid.sid.pdsid-plan :as pd-plan]
   [usbsid.sid.sidemu-plan :as se-plan]
   [usbsid.sid.skpico-plan :as sk-plan]
   [usbsid.sid.tesid-plan :as te-plan]
   [usbsid.sid.tone :as tone]
   [usbsid.ui.dialogs :as dialogs]
   [usbsid.ui.sections.clone :as s-clone]
   [usbsid.ui.sections.midi :as s-midi]
   [usbsid.ui.sections.tesid :as s-tesid]
   [usbsid.ui.sections.midi-patches :as s-patches]
   [usbsid.ui.sections.network :as s-net]
   [usbsid.window-prefs :as w-prefs]
   [usbsid.logging :refer [severe]])
  (:import
   [javafx.scene Node]
   [javafx.scene.control TextInputControl]
   [javafx.stage FileChooser FileChooser$ExtensionFilter]))


;;; Moar then two!

(defmulti handle :event/type)

(defmethod handle :default [event]
  (println "Unhandled event:" event))

(defmethod handle :navigate [{:keys [section]}]
  (state/set-section! section)
  (when (s-clone/shell-chip? section)
    (handle {:event/type :clone-open :section section})))

(defmethod handle :refresh [_]
  (try
    (swap! state/*state update :app-nonce (fnil inc 0))
    (catch Exception e
      (severe (str "Exception during dev/refresh-app: " (.getMessage e)) e))))

(defn config-change-plan
  "Ordered steps for one config change, given the `:connection` map.
   Always update UI state first. Add a board write after it only for a
   connected v0.7+ board: a re-read after writing wins over the UI value."
  [connection path value]
  (cond-> [[:state path value]]
    (and (not= path [:last-preset])
         (not (#{:unknown :legacy} (:fw-line connection)))
         (= (:status connection) :connected))
    (conj [:driver path value])))

(defmethod handle :config-changed [{:keys [path value]}]
  (doseq [[step p v] (config-change-plan (:connection @state/*state) path value)]
    (case step
      :state  (state/set-config-value! p v)
      :driver (driver/set-config! p v))))

(defmethod handle :set-clock-link [{:keys [value]}]
  (if (driver/connected?)
    (driver/set-clock-link! value)
    (state/log! "Clock link needs a connected board")))

(defmethod handle :set-midi-uart [{:keys [enabled gpio]}]
  (let [cur (get-in @state/*state [:config :midi-uart])]
    (cond
      (not (driver/connected?))
      (state/log! "MIDI UART in needs a connected board")

      ;; Pin pick while disabled: remember it, send it on enable
      (and (not enabled) (not (:enabled cur)))
      (swap! state/*state assoc-in [:config :midi-uart :gpio] gpio)

      :else
      (driver/set-midi-uart! enabled gpio))))

(defmethod handle :set-midi-uart-pin [{:keys [fx/event]}]
  (when-let [gpio (some-> event parse-long)]
    (handle {:event/type :set-midi-uart
             :enabled    (boolean (get-in @state/*state [:config :midi-uart :enabled]))
             :gpio       gpio})))

(defmethod handle :connect [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/connect!))

(defmethod handle :disconnect [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/disconnect!))

;; An unreadable board clears the selection: a picker never shows one board
;; while CONNECT opens another.
(defmethod handle :board-selected [{board :fx/event}]
  (when board
    (swap! state/*state assoc-in [:boards :selected]
           (when (boards/selectable? board)
             (:serial board)))))

(defmethod handle :boards-refresh [_]
  (driver/refresh-boards!))

(defmethod handle :read-config [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/read-config!))

(defmethod handle :write-config [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/write-config!))

(defmethod handle :save-config [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/save-reboot!))

(defmethod handle :reset-config [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/reset-config!))

(defmethod handle :detect-sids [_]
  (driver/detect-sids!))

(defmethod handle :apply-preset [{:keys [preset]}]
  (if (driver/connected?)
    (driver/apply-preset! preset)
    (state/log!
     (str "Preset " (name preset) " selected (not connected - connect board to apply)"))))

(defmethod handle :apply-config [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/apply-config!))

(defmethod handle :save-noreset [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (let [saved (driver/save-config!)]
    (deref saved)
    (handle {:event/type :read-config})))

(defmethod handle :reload-flash [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/reload-config!))

(defmethod handle :auto-detect [_]
  (driver/auto-detect!))

(defmethod handle :detect-clones [_]
  (driver/detect-clones!))

(defmethod handle :test-all-sids [_]
  (driver/test-all-sids!))

(defmethod handle :test-sid [{:keys [n]}]
  (driver/test-sid! n))

(defmethod handle :stop-tests [_]
  (driver/stop-tests!))

;;; TEST TONE

(defmethod handle :tone-sid [{:keys [fx/event]}]
  (let [n (some (fn [o] (when (= event (:label o)) (:key o)))
                (tone/sid-options (:config @state/*state)))]
    (when n (state/tone-ui-assoc! :sid n))))

(defmethod handle :tone-wave [{:keys [fx/event]}]
  (when-let [k (some (fn [w] (when (= event (:label w)) (:key w))) tone/waveforms)]
    (state/tone-ui-assoc! :wave k)))

(defmethod handle :play-tone [_]
  (let [s       (select-keys @state/*state [:config :tone-ui])
        options (tone/sid-options (:config s))
        sid     (tone/resolve-sid options (get-in s [:tone-ui :sid]))
        wave    (get-in s [:tone-ui :wave] :pulse)]
    (when (and sid (driver/connected?) (state/tone-ui-try-busy!))
      (state/tone-ui-assoc! :msg "Playing...")
      (future
        (let [msg (try
                    (let [r @(driver/play-tone! (:base sid) wave)]
                      (if (map? r) (:message r) "Tone failed"))
                    (catch Throwable t
                      (str "Tone error: " (.getName (class t)))))]
          (state/tone-ui-assoc! :busy false :msg msg))))
    nil))

(defmethod handle :restart-bus [_]
  (driver/restart-bus!))

(defmethod handle :restart-clk [_]
  (driver/restart-clk!))

(defmethod handle :sync-pios [_]
  (driver/sync-pios!))

(defmethod handle :reset-sids [_]
  (driver/reset-sids!))

(defmethod handle :reset-sid-registers [_]
  (driver/reset-sid-registers!))

(defmethod handle :mute-sids [{:keys [value]}]
  (driver/mute-sids! value))

(defmethod handle :hotflip-sockets [_]
  (driver/hotflip-sockets!))

(defmethod handle :toggle-audio [_]
  (driver/toggle-audio!))

(defmethod handle :reset-mcu [_]
  (driver/reset-mcu!))

(defmethod handle :bootloader [_]
  (driver/bootloader!))

(defmethod handle :popup-show [{:keys [key]}]
  (swap! state/*state assoc :hover-popup key))

(defmethod handle :popup-hide [{:keys [key]}]
  (swap! state/*state
         (fn [s]
           (if (= (:hover-popup s) key)
             (assoc s :hover-popup nil)
             s))))

(defmethod handle :open-url [{:keys [url]}]
  (let [desktop (java.awt.Desktop/getDesktop)]
    (when (.isSupported desktop java.awt.Desktop$Action/BROWSE)
      (.browse desktop (java.net.URI. url)))))

(defmethod handle :confirm-config [_]
  (driver/confirm-config!))

(defn- ini-ext-filter []
  (FileChooser$ExtensionFilter. "INI files" ^"[Ljava.lang.String;" (into-array String ["*.ini"])))

(declare net-fill-form! net-run!)

(defn- ensure-net!
  "Return the network board map of state :net, read from a connected board
   with network support when absent. Return nil without one. Blocks."
  []
  (let [{:keys [net connection]} @state/*state]
    (or net
        (when (and (= :connected (:status connection)) (model/supports? connection :net))
          (let [m (deref (driver/read-net!))]
            (when (map? m) m))))))

(defn export-ini!
  "Write the config of state `s` and the network settings to `file`. Return
   a future."
  [^java.io.File file s]
  (future
    (try
      (spit file (ini-io/config->ini (:config s)
                                     (get-in s [:connection :fw-version])
                                     (ensure-net!)))
      (swap! state/*state assoc-in [:connection :config-status] :exportini)
      (state/log! (str "Config exported to " (.getName file)))
      (catch Exception e
        (state/log! (str "Config export failed: " (.getMessage e)))))))

(defn import-network!
  "Fill network form with form values `values` of an INI, on top of board
   values. Skip WiFi values on a USB network build. Nothing is sent
   before an APPLY."
  [values]
  (net-run!
   (fn []
     (if-let [board (ensure-net!)]
       (let [usb?  (boolean (:usbnet-build board))
             kept  (cond-> values usb? (dissoc :ssid :wifi))]
         (net-fill-form!)
         (state/net-ui-update! update :form merge kept)
         (when (not= kept values)
           (state/log! "INI WiFi settings skipped: USB network build"))
         (state/net-ui-assoc! :msg (if usb?
                                     "Loaded from INI, press APPLY to send."
                                     "Loaded from INI, press APPLY to send. The WiFi password is not part of an INI."))
           (state/log! "Network settings of the INI loaded, press APPLY on the network screen to send them"))
       (state/log! "Network settings of the INI not loaded: no board with network support connected")))))

(defmethod handle :export-ini [_]
  (let [s    @state/*state
        fc   (doto (FileChooser.)
               (.setTitle "Save Configuration as INI")
               (.setInitialFileName "USBSID-Pico-cfg.ini")
               (-> .getExtensionFilters (.add (ini-ext-filter))))
        file (.showSaveDialog fc nil)]
    (when file
      (export-ini! file s))))

(def ini-write-text
  "Question after loading an INI with a board connected."
  (str "Write all loaded settings to the board?\n\n"
       "WARNING: chip and SID types of the file must match the chips in your sockets. "
       "On PCB v1.5 and newer they select the socket voltage, a wrong voltage can damage a real SID.\n\n"
       "Settings go to board RAM, press SAVE CFG to keep and apply them. "
       "CANCEL leaves the board unchanged."))

(defn offer-ini-write!
  "Ask to write a loaded INI to the connected board. Firmware 0.7.0 and newer
   only, older firmware has a WRITE CFG button."
  []
  (let [{:keys [status fw-line]} (:connection @state/*state)]
    (when (and (= :connected status) (= :v0_7 fw-line))
      (dialogs/confirm! "Write loaded settings" ini-write-text driver/write-config!))))

(defmethod handle :import-ini [_]
  (let [fc   (doto (FileChooser.)
               (.setTitle "Load Configuration from INI")
               (-> .getExtensionFilters (.add (ini-ext-filter))))
        file (.showOpenDialog fc nil)]
    (when file
      (let [ini-str     (slurp file)
            base-cfg    (:config @state/*state)
            new-cfg     (ini-io/ini->config ini-str base-cfg)
            ini-ver     (ini-io/ini->version ini-str)
            ini-line    (state/fw-version->line ini-ver)
            board-line  (get-in @state/*state [:connection :fw-line])]
        (when (and board-line ini-line (not= board-line ini-line))
          (state/log!
           (format "INI source fw %s differs from connected board (%s) - cross-version import"
                   (or ini-ver "?") (name board-line))))
        (when (= board-line :legacy)
          (doseq [sk [:socket-one :socket-two]
                  :let [chip (get-in new-cfg [sk :chiptype])]
                  :when (and chip (not (model/legacy-supports-chip? chip)))]
            (state/log! (format "INI %s chiptype %s has no v0.5/0.6 equivalent - will be dropped on write"
                                (name sk) (name chip)))))
        (swap! state/*state
               #(-> %
                    (assoc :config new-cfg :dirty true)
                    (assoc-in [:connection :config-status] :importini)))
        (state/log! (str "Config imported from " (.getName file)))
        (when (= :connected (get-in @state/*state [:connection :status]))
          (doseq [note (ini-io/reboot-settings-notes ini-str base-cfg)]
            (state/log! note)))
        (when-let [net (not-empty (ini-io/ini->network ini-str))]
          (import-network! net))
        (offer-ini-write!)))))

(defn config-changed!
  [path value]
  (handle {:event/type :config-changed
           :path path
           :value value}))

(defn chiptype-changed!
  [socketkey value]
  (state/set-chiptype! (if (= socketkey :socket-one) :chipone :chiptwo) value))


;;; MIDI section

(defmethod handle :midi-load-state [_]
  (driver/midi-load-state!))

(defmethod handle :midi-save-state [_]
  (driver/midi-save-state!))

(defmethod handle :midi-reset-state [_]
  (dialogs/confirm!
   "Reset MIDI state"
   "Reset the MIDI state to defaults and erase its flash slots?"
   driver/midi-reset-state!))

(defmethod handle :midi-app-start [_]
  (driver/c64-midiapp-start!))

(defmethod handle :midi-app-stop [_]
  (driver/c64-midiapp-stop!))

(defmethod handle :midi-app-restart [_]
  (driver/c64-midiapp-restart!))

(defmethod handle :midi-app-selected [{:keys [fx/event]}]
  (when-let [app (s-midi/label->app event)]
    (let [old (get-in @state/*state [:config :midi :emulator-app])]
      (handle {:event/type :config-changed
               :path       [:midi :emulator-app]
               :value      app})
      (when (s-midi/popup-needed? old app (w-prefs/get-pref :midi-app-popup-hide false))
        (dialogs/info-opt-out!
         "C64 MIDI app"
         s-midi/app-popup-text
         "Do not show this again"
         #(w-prefs/set-pref! :midi-app-popup-hide true))))))


;;; MIDI section: CC map tab

(defmethod handle :midi-tab [{:keys [tab]}]
  (midi-session/set-tab! tab))

(defmethod handle :midi-ports-refresh [_]
  (midi-session/refresh-ports!))

(defmethod handle :midi-port-selected [{:keys [fx/event]}]
  (when event
    (midi-session/select-port! event)))

(defmethod handle :ccmap-edit [{:keys [id fx/event]}]
  (midi-session/edit! id event))

(defmethod handle :ccmap-read [_]
  (midi-session/read!))

(defmethod handle :ccmap-set [{:keys [id]}]
  (midi-session/set-row! id))

(defmethod handle :ccmap-reset [{:keys [mode]}]
  (dialogs/confirm!
   "Reset CC map"
   (if (= mode 0)
     "Reset the CC map to the firmware defaults?"
     "Clear all remappable ids of the CC map?")
   #(midi-session/reset-map! mode)))

(defn- ccmap-json-filter []
  (FileChooser$ExtensionFilter. "CC map presets" ^"[Ljava.lang.String;" (into-array String ["*.json"])))

(defmethod handle :ccmap-preset-save [_]
  (let [fc   (doto (FileChooser.)
               (.setTitle "Save CC map preset")
               (.setInitialFileName "usbsid-ccmap.json")
               (-> .getExtensionFilters (.add (ccmap-json-filter))))
        file (.showSaveDialog fc nil)]
    (when file
      (midi-session/save-preset! file))))

(defmethod handle :ccmap-preset-load [_]
  (let [fc   (doto (FileChooser.)
               (.setTitle "Load CC map preset")
               (-> .getExtensionFilters (.add (ccmap-json-filter))))
        file (.showOpenDialog fc nil)]
    (when file
      (midi-session/load-preset! file))))

(defmethod handle :ccmap-preset-apply [_]
  (dialogs/confirm!
   "Apply CC map preset"
   (str "The CC map is cleared first, then every id of the preset is set.\n"
        "The preset is applied to the board RAM only.")
   midi-session/apply-preset!))


;;; MIDI section: PATCHES tab

(defn- patch-ui [] (:midi-ui @state/*state))

(defn- patch-async-text
  "Run `f` off the FX thread. A throwable becomes the patch status line."
  [label f]
  (future
    (try (f)
         (catch Throwable t
           (state/midi-ui-update! s-patches/with-msg
                                  (str label " failed: " (or (.getMessage t) (str (class t)))))))))

(defmethod handle :patch-kind-selected [{:keys [fx/event]}]
  (when-let [kind (s-patches/label->kind event)]
    (when (not= kind (s-patches/kind-of (patch-ui)))
      (state/midi-ui-update! s-patches/with-kind kind))))

(defmethod handle :patch-slot-selected [{:keys [fx/event]}]
  (when-let [slot (s-patches/parse-index event)]
    (state/midi-ui-update! s-patches/with-slot slot)))

(defmethod handle :patch-channel-selected [{:keys [fx/event]}]
  (when-let [ch (s-patches/parse-index event)]
    (state/midi-ui-assoc! :patch-channel (dec ch))))

(defmethod handle :patch-edit [{:keys [field fx/event]}]
  (state/midi-ui-update! s-patches/with-edit field event))

(defmethod handle :patch-read [_]
  (let [m (patch-ui) kind (s-patches/kind-of m) slot (s-patches/slot-of m)]
    (midi-session/read-patch!
     kind slot #(state/midi-ui-update! s-patches/read-done kind slot %))))

(defmethod handle :patch-read-all [_]
  (let [kind (s-patches/kind-of (patch-ui))]
    (midi-session/read-all-patches!
     kind #(state/midi-ui-update! s-patches/read-all-done kind %))))

(defmethod handle :patch-write [_]
  (let [m (patch-ui) kind (s-patches/kind-of m) slot (s-patches/slot-of m)
        {:keys [data errors]} (s-patches/form-result m)]
    (if errors
      (state/midi-ui-update! s-patches/with-errors errors "WRITE SLOT not sent: fix the marked fields.")
      (midi-session/write-patch!
       kind slot data #(state/midi-ui-update! s-patches/write-done kind slot %)))))

(defmethod handle :patch-capture [_]
  (let [m (patch-ui) kind (s-patches/kind-of m) slot (s-patches/slot-of m)
        ch (s-patches/channel-of m)]
    (midi-session/capture-patch!
     kind ch slot #(state/midi-ui-update! s-patches/capture-done kind ch slot %))))

(defn- patch-chooser
  "A FileChooser with a title and one extension filter."
  [title desc ext]
  (doto (FileChooser.)
    (.setTitle title)
    (-> .getExtensionFilters
        (.add (FileChooser$ExtensionFilter. desc ^"[Ljava.lang.String;" (into-array String [ext]))))))

(defmethod handle :patch-save-file [_]
  (let [m (patch-ui) kind (s-patches/kind-of m)
        {:keys [data errors]} (s-patches/form-result m)]
    (if errors
      (state/midi-ui-update! s-patches/with-errors errors "SAVE FILE not written: fix the marked fields.")
      (let [fc   (doto (patch-chooser "Save patch" "Patch files" "*.json")
                   (.setInitialFileName (str "usbsid-" (name kind) ".json")))
            file (.showSaveDialog fc nil)]
        (when file
          (patch-async-text
           "SAVE FILE"
           #(let [r (patchio/save-patch-json! file kind data)]
              (state/midi-ui-update!
               s-patches/with-msg
               (if (:ok r)
                 (str "Saved to " (.getName ^java.io.File file) ".")
                 (str "SAVE FILE failed: " (s-patches/error-message r) "."))))))))))

(defmethod handle :patch-load-file [_]
  (let [file (.showOpenDialog (patch-chooser "Load patch" "Patch files" "*.json") nil)]
    (when file
      (patch-async-text
       "LOAD FILE"
       #(state/midi-ui-update! s-patches/file-loaded (.getName ^java.io.File file)
                               (patchio/load-patch-json file))))))

(defmethod handle :patch-export-syx [_]
  (let [{:keys [items errors]} (s-patches/export-items (patch-ui))]
    (if errors
      (state/midi-ui-update! s-patches/with-errors errors "EXPORT SYX not written: fix the marked fields.")
      (let [fc   (doto (patch-chooser "Export SysEx" "SysEx files" "*.syx")
                   (.setInitialFileName "usbsid-patches.syx"))
            file (.showSaveDialog fc nil)]
        (when file
          (patch-async-text
           "EXPORT SYX"
           #(let [r (patchio/export-syx! file items)]
              (state/midi-ui-update!
               s-patches/with-msg
               (if (:ok r)
                 (format "Exported %d slots to %s." (count items) (.getName ^java.io.File file))
                 (str "EXPORT SYX failed: " (s-patches/error-message r) "."))))))))))

(defmethod handle :patch-import-syx [_]
  (let [file (.showOpenDialog (patch-chooser "Import SysEx" "SysEx files" "*.syx") nil)]
    (when file
      (patch-async-text
       "IMPORT SYX"
       #(state/midi-ui-update! s-patches/syx-imported (.getName ^java.io.File file)
                               (patchio/import-syx file))))))

(defmethod handle :patch-write-imported [_]
  (when-let [items (seq (:items (:patch-import (patch-ui))))]
    (dialogs/confirm!
     "Write imported patches"
     (format "Write %d imported patches to the board RAM?\nExisting slots are overwritten." (count items))
     #(midi-session/write-patches!
       (mapv (fn [i] (select-keys i [:kind :index :data])) items)
       (fn [r] (state/midi-ui-update! s-patches/imported-done r))))))


;;; NETWORK section

(defn- psk-field
  "PSK control reached from source node of `event`, nil when absent."
  [event]
  (let [src (some-> ^java.util.EventObject event .getSource)]
    (when (instance? Node src)
      (let [n (some-> ^Node src .getScene (.lookup "#net-psk"))]
        (when (instance? TextInputControl n) n)))))

(defn- psk-text
  "Text of the PSK control, empty string when absent."
  [^TextInputControl field]
  (if field (.getText field) ""))

(defn- clear-psk!
  "Clear the PSK control. Call on the FX thread."
  [^TextInputControl field]
  (when field (.clear field)))

(defn net-fill-form!
  "Fill staged form from the board map in state :net. Clear errors."
  []
  (when-let [board (:net @state/*state)]
    (state/net-ui-assoc! :form (s-net/board->form board) :errors {})))

(defn- net-run!
  "Run `f` (no args) in a future while :busy is set. Return nil."
  [f]
  (when (state/net-ui-try-busy!)
    (future
      (try (f)
           (catch Throwable t
             (state/net-ui-assoc! :msg (str "Network error: " (.getName (class t)))))
           (finally (state/net-ui-assoc! :busy false)))))
  nil)

(defmethod handle :net-edit [{:keys [key fx/event]}]
  (state/net-ui-update! (fn [m] (-> m
                                    (assoc-in [:form key] event)
                                    (update :errors dissoc key)))))

(defmethod handle :net-toggle [{:keys [key fx/event]}]
  (state/net-ui-update! assoc-in [:form key] (.isSelected ^javafx.scene.control.ToggleButton (.getSource ^java.util.EventObject event))))

(defmethod handle :net-bt-toggle [{:keys [fx/event]}]
  (let [on? (.isSelected ^javafx.scene.control.ToggleButton (.getSource ^java.util.EventObject event))]
    (net-run! (fn [] (deref (driver/set-bt-nsd! on?))))))

(defmethod handle :net-ip-mode [{:keys [fx/event]}]
  (when-let [mode (some #(when (= event (:label %)) (:key %)) net/ip-modes)]
    (state/net-ui-update! (fn [m] (-> m
                                      (assoc-in [:form :usbnet-ip-mode] mode)
                                      (update :errors dissoc :static-ip :netmask :gateway))))))

(defmethod handle :net-usbnet-toggle [{:keys [fx/event]}]
  (let [button ^javafx.scene.control.ToggleButton (.getSource ^java.util.EventObject event)
        on?    (.isSelected button)
        board  (:net @state/*state)]
    ; keep board position until board reports a change
    (.setSelected button (boolean (:usbnet board)))
    (when (s-net/usbnet-toggle-change? board on?)
      (dialogs/confirm!
       "USB network" (s-net/usbnet-confirm-text on?)
       (fn []
         (net-run!
          (fn []
            (state/net-ui-assoc!
             :msg (if (true? (deref (driver/set-usbnet! on?)))
                    "USB network switched, board reboots. Press READ after it returns."
                    "Nothing changed, see the log.")))))))))

(defmethod handle :net-read [_]
  (net-run!
   (fn []
     (if (map? (deref (driver/read-net!)))
       (do (net-fill-form!) (state/net-ui-assoc! :msg "Network config read."))
       (state/net-ui-assoc! :msg "Network read failed.")))))

(defn net-apply-staged!
  "Send an apply form (a PSK, when set, is inside it) to the board, then
   refill that form. The form stays in this call only. Return nil."
  [form]
  (net-run!
   (fn []
     (let [sent (deref (driver/apply-net! form))]
       (net-fill-form!)
       (state/net-ui-assoc! :msg (if (true? sent) "Network settings applied." "Nothing applied, see the log."))))))

(defmethod handle :net-apply [{:keys [fx/event]}]
  (let [field (psk-field event)
        psk   (psk-text field)
        s     @state/*state
        board (:net s)
        uif   (get-in s [:net-ui :form])]
    (cond
      (or (nil? board) (nil? uif))
      (state/net-ui-assoc! :msg "Press READ first.")

      :else
      (let [{:keys [errors confirm? confirm-text] none? :empty?} (s-net/apply-decision board uif psk)
            go (fn []
                 (clear-psk! field)
                 (net-apply-staged! (:form (s-net/staged->form uif psk))))]
        (cond
          (seq errors) (state/net-ui-assoc! :errors errors :msg "Fix the marked fields.")
          none?        (state/net-ui-assoc! :errors {} :msg "No changes.")
          confirm?     (do (state/net-ui-assoc! :errors {} :msg nil)
                           (dialogs/confirm! "Apply network" confirm-text go))
          :else        (do (state/net-ui-assoc! :errors {} :msg nil)
                           (go)))))))

(defmethod handle :net-forget [{:keys [fx/event]}]
  (let [field (psk-field event)]
    (dialogs/confirm!
     "Forget network" (if (model/supports? (:connection @state/*state) :usbnet)
                        s-net/usbnet-forget-confirm-text
                        s-net/forget-confirm-text)
     (fn []
       (clear-psk! field)
       (net-run!
        (fn []
          (deref (driver/forget-net!))
          (net-fill-form!)
          (state/net-ui-assoc! :msg "Network settings forgotten.")))))))


;;; CLONE CHIP sections

(defn- clone-run!
  "Run `f` (no args) in a future while a :busy flag of the :clone-ui entry
   of `socket-key` is set. Refuse when any entry is busy. Return the future,
   nil when refused."
  [socket-key f]
  (when (state/clone-ui-try-busy! socket-key)
    (future
      (try (f)
           (catch Throwable t
             (state/clone-ui-assoc! socket-key :msg (str "Clone error: " (.getName (class t)))))
           (finally (state/clone-ui-assoc! socket-key :busy false))))))

(defn- clone-ctx
  "Return gate input map for `chip-key` in `socket-key` from the state."
  [chip-key socket-key]
  (let [s @state/*state]
    {:connection (:connection s) :config (:config s)
     :chip-key chip-key :socket-key socket-key
     :cs2-text (get-in s [:clone-ui socket-key :cs2-text])}))

(declare arm2sid-cs2-refusal)

(defn- clone-read-caps!
  "Read capabilities of every SID of a socket into its :clone-ui entry.
   Call inside `clone-run!`."
  [chip-key socket-key]
  (let [{:keys [config]} (clone-ctx chip-key socket-key)
        n    (get s-clone/socket-number socket-key)
        caps (into {}
                   (for [sid (s-clone/sids-of-socket config socket-key)]
                     [sid (or (driver/clone-caps n sid) {:ok false :status nil})]))]
    (state/clone-ui-assoc! socket-key
                           :chip chip-key :caps caps
                           :msg (if (every? :ok (vals caps)) "Capabilities read." "Capabilities not available."))
    ;; Socket two of an ARM2SID may carry only CS2, the map of socket one tells
    (when (= :arm2sid chip-key)
      (state/clone-ui-assoc! socket-key :cs2-text
                             (when (= :socket-two socket-key)
                               (arm2sid-cs2-refusal socket-key 1))))))

(declare clone-read-on-open! sidemu-custom-refusal)

(defn- socket-caps
  "Return capabilities of SID `sid` in `socket-key` with SID types of
  the firmware line of its chip."
  [state socket-key sid]
  (let [entry (get-in state [:clone-ui socket-key])]
    (s-clone/line-caps (get-in entry [:caps sid]) (s-clone/u64-line? entry))))

(defn clone-open!
  "Read capabilities of socket `socket-key` for `chip-key` off the FX
   thread unless a pre gate refuses. With `settings?` read chip
   settings in one session when the gate stays open. Return the future,
   nil when refused."
  ([chip-key socket-key] (clone-open! chip-key socket-key false))
  ([chip-key socket-key settings?]
   (swap! state/*state state/prune-clone-ui)
   (when (nil? (s-clone/pre-gate (clone-ctx chip-key socket-key)))
     (clone-run! socket-key
                 (fn []
                   (clone-read-caps! chip-key socket-key)
                   (when settings?
                     (clone-read-on-open! chip-key socket-key)))))))

(defmethod handle :clone-open [{:keys [section]}]
  (let [s    @state/*state
        sock (s-clone/selected-socket (:clone-ui s) (:connection s) section)]
    (when sock
      (state/clone-ui-update! assoc-in [:selected section] sock)
      (clone-open! section sock true))))

(defmethod handle :clone-refresh [{:keys [section socket]}]
  (clone-open! section socket))

(defmethod handle :clone-select-socket [{:keys [section] value :fx/event}]
  (when-let [sk (first (for [[k l] s-clone/socket-label :when (= l value)] k))]
    (state/clone-ui-update! assoc-in [:selected section] sk)
    (clone-open! section sk true)))

(defmethod handle :clone-stage-type [{:keys [socket sid] value :fx/event}]
  (let [caps (socket-caps @state/*state socket sid)]
    (when-let [k (s-clone/label->key (s-clone/caps->type-options caps) value)]
      (state/clone-ui-update! assoc-in [socket :type-staged sid] {:type k :variant 0}))))

(defmethod handle :clone-stage-variant [{:keys [section socket sid] value :fx/event}]
  (let [s    @state/*state
        caps (socket-caps s socket sid)
        cur  (s-clone/normalize-staged section caps
                                       (get-in s [:clone-ui socket :type-staged sid])
                                       (get-in s [:config socket (get {1 :sid1 2 :sid2} sid) :type]))]
    (when-let [v (and cur (s-clone/label->key
                           (s-clone/variant-options section (:type cur) caps) value))]
      (state/clone-ui-update! assoc-in [socket :type-staged sid] (assoc cur :variant v)))))

(def ^:private chips-with-settings
  #{:fpgasid :armsid :arm2sid :pdsid :sidemu :skpico :backsid})

(defn- forget-chip-values!
  "Drop read and staged chip settings of `socket-key`: a type request or
   a sync may change them in the chip."
  [section socket-key]
  (when (chips-with-settings section)
    (state/clone-ui-update!
     (fn [m] (if (get m socket-key)
               (update m socket-key dissoc :values :staged)
               m)))))

(declare tesid-resend!)

(defmethod handle :clone-set-type [{:keys [section socket sid]}]
  (let [s     @state/*state
        ctx   (clone-ctx section socket)
        caps  (socket-caps s socket sid)
        stg   (s-clone/normalize-staged section caps
                                        (get-in s [:clone-ui socket :type-staged sid])
                                        (get-in s [:config socket (get {1 :sid1 2 :sid2} sid) :type]))
        gate  (s-clone/gate-view (assoc ctx :caps (get-in s [:clone-ui socket :caps 1])))]
    (when (and (:ok gate)
               (s-clone/button-enabled? :apply {:gate gate :caps caps :staged stg :chip section
                                                :busy? (state/clone-busy? (:clone-ui s))}))
      (clone-run!
       socket
       (fn []
         (if-let [refusal (or (sidemu-custom-refusal section socket sid stg)
                              (when (= :arm2sid section) (arm2sid-cs2-refusal socket sid)))]
           (state/clone-ui-update! assoc-in [socket :sid-msgs sid] refusal)
           (let [type-id (:id (get model/sid-type-by-key (:type stg)))
                 r       (deref (driver/clone-set-sidtype! (get s-clone/socket-number socket)
                                                           sid type-id (:variant stg)))
                 {:keys [ok text]} (s-clone/set-type-outcome r type-id)]
             (state/clone-ui-update!
              (fn [m]
                (cond-> (assoc-in m [socket :sid-msgs sid] text)
                  ok (update-in [socket :type-staged] dissoc sid))))
             (forget-chip-values! section socket)
             (when (and (map? r) (some? (:status r))) (deref (driver/read-config!)))
             (swap! state/*state state/prune-clone-ui)
             (when (and ok (= :tesid section)) (tesid-resend! socket)))))))))

(defmethod handle :clone-sync [{:keys [section socket]}]
  (let [s    @state/*state
        gate (s-clone/gate-view (assoc (clone-ctx section socket)
                                       :caps (get-in s [:clone-ui socket :caps 1])))]
    (when (s-clone/button-enabled? :sync {:gate gate :busy? (state/clone-busy? (:clone-ui s))})
      (dialogs/confirm!
       "Sync chips to board"
       (s-clone/sync-confirm-text section)
       (fn []
         (clone-run!
          socket
          (fn []
            (let [r (deref (driver/clone-sync! (s-clone/sync-mask socket)))]
              (state/clone-ui-assoc! socket :msg (s-clone/sync-results-text r))
              (forget-chip-values! section socket)
              (when (and (map? r) (some? (:status r))) (deref (driver/read-config!)))
              (swap! state/*state state/prune-clone-ui)))))))))

(defmethod handle :clone-run-plan
  ;; Hook for chip settings: `plan-fn` takes a :clone-ui entry of the
  ;; socket and returns a `usbsid.sid.bus` plan, nil for nothing to do.
  ;; `on-result` (optional) takes a run result, after the message is set.
  [{:keys [section socket sid plan-fn on-result opts]}]
  (let [s     @state/*state
        gate  (s-clone/gate-view (assoc (clone-ctx section socket)
                                        :caps (get-in s [:clone-ui socket :caps 1])))]
    (when (and (:ok gate) (not (state/clone-busy? (:clone-ui s))))
      (clone-run!
       socket
       (fn []
         (if-let [plan (plan-fn (get-in @state/*state [:clone-ui socket]))]
           (let [r (deref (driver/run-clone-plan! section (get s-clone/socket-number socket)
                                                  (or sid 1) plan (or opts {})))
                 r (if (map? r) r {:ok false :message "The plan did not run"})]
             (state/clone-ui-assoc! socket
                                    :last-plan-result r
                                    :msg (if (:ok r) "Done." (or (:message r) "The plan failed.")))
             (when on-result (on-result r)))
           (state/clone-ui-assoc! socket :msg "Nothing to do.")))))))


;;; Chip setting sessions

(defn- clone-plan!
  "Run `plan` on SID `sid` of the `chip-key` chip in `socket-key` and wait.
   Return the result map."
  [chip-key socket-key sid plan]
  (let [r (deref (driver/run-clone-plan! chip-key (get s-clone/socket-number socket-key)
                                         sid plan))]
    (if (map? r) r {:ok false :message "The plan did not run"})))

(defn- plan-error
  "Return text of failed plan result `r`."
  [r]
  (or (:message r)
      (when (string? (:error r)) (:error r))
      "the plan failed"))

(defn- clone-gate-open?
  "True when the gate of `chip-key` in `socket-key` is open and no clone
   session runs."
  [chip-key socket-key]
  (let [s (:clone-ui @state/*state)]
    (and (:ok (s-clone/gate-view (assoc (clone-ctx chip-key socket-key)
                                        :caps (get-in s [socket-key :caps 1]))))
         (not (state/clone-busy? s)))))


(defn- arm2sid-cs2-refusal
  "Return refusal text of SID `sid` of an ARM2SID in `socket-key` when
   the map of socket one SID 1 places a role behind CS2 and its target has no
   config endpoint, else nil. `image1` is a known SID 1 image of socket one,
   else the map is read through socket one SID 1. Write nothing. A socket one
   that is no gated ARM2SID or a failed read gives nil. Call inside
   `clone-run!`."
  ([socket-key sid] (arm2sid-cs2-refusal socket-key sid nil))
  ([socket-key sid image1]
   (when (or (= :socket-two socket-key) (= 2 sid))
     (let [n (get s-clone/socket-number socket-key)]
       (if (and image1 (= :socket-one socket-key))
         (arm-plan/cs2-refusal image1 n sid)
         (when (nil? (s-clone/pre-gate (clone-ctx :arm2sid :socket-one)))
           (let [r (clone-plan! :arm2sid :socket-one 1 (arm-plan/emulation-plan))]
             (when (:ok r)
               (arm-plan/cs2-refusal (arm-plan/decode-memory (:by-tag r)) n sid)))))))))

(defn- sidemu-custom-refusal
  "Read flags of a staged SIDEmu custom model before the type request.
   Return refusal text, nil when the request may go out. Call inside
   `clone-run!`."
  [chip-key socket-key sid {:keys [type variant]}]
  (when (and (= :sidemu chip-key) (se-plan/custom-variant? variant))
    (let [r (clone-plan! chip-key socket-key sid (se-plan/custom-flags-plan variant))]
      (if (:ok r)
        (se-plan/check-custom-model variant type (get (:by-tag r) :custom-flags))
        (str "Custom model flags not read: " (plan-error r))))))


;;; FPGASID settings

;; Every session runs with SID 1: a config endpoint for both SIDs sits at the
;; first SID address of that socket.

(defn- fpgasid-run!
  "Run `plan` on the FPGASID in `socket-key` and wait, with `label` as its log
   text. Return the result map."
  [socket-key label plan]
  (clone-plan! :fpgasid socket-key 1 (assoc plan :label label)))

(defn- fpgasid-base [socket-key]
  (get-in @state/*state [:config socket-key :sid1 :addr]))

(defn- fpgasid-read-sid!
  "Read the live registers of SID `sid`. Return `{:raw {reg byte}}` or
   `{:error text}`."
  [socket-key sid fpga-rev]
  (let [r (fpgasid-run! socket-key (format "reading FPGASID SID %d registers" sid)
                        (fs-plan/read-plan (fpgasid-base socket-key) sid fpga-rev))]
    (if (:ok r)
      {:raw (fs-plan/raw-from-result (:by-tag r) :reg)}
      {:error (format "SID %d read failed: %s" sid (plan-error r))})))

(defn- fpgasid-read!
  "Read diagnostics, stored slots and live registers of every SID that a
   chip revision allows into the :values of `socket-key`. A failure drops the
   values. Call inside `clone-run!`."
  [socket-key]
  (let [fail! (fn [text]
                (state/clone-ui-update! update socket-key dissoc :values)
                (state/clone-ui-assoc! socket-key :msg text))
        r     (fpgasid-run! socket-key "reading FPGASID diagnostics and stored slots"
                            (fs-plan/diag-plan (fpgasid-base socket-key)))
        diag  (when (:ok r) (fs-plan/decode-diag (:by-tag r)))]
    (if-not diag
      (fail! (str "Read failed: " (if (:ok r) "incomplete reply" (plan-error r))))
      (let [rev  (:fpga-rev diag)
            sid2 (>= rev fs-plan/min-sid2-rev)]
        (loop [[sid & more] (if sid2 [1 2] [1])
               raws         {}]
          (if sid
            (let [{:keys [raw error]} (fpgasid-read-sid! socket-key sid rev)]
              (if error
                (fail! error)
                (recur more (assoc raws sid raw))))
            (state/clone-ui-assoc!
             socket-key
             :values {:diag diag :raw raws}
             :msg (if sid2
                    "FPGASID read."
                    (format "FPGASID read. SID 2 needs FPGA revision %d or higher."
                            fs-plan/min-sid2-rev)))))))))

(defn- register-text [{:keys [reg wrote] got :read}]
  (format "$%02X wrote $%02X, read %s" reg wrote (if got (format "$%02X" got) "nothing")))

(defn- fpgasid-write-sid!
  "Write the items of `values` to SID `sid`: fresh register read, guarded
   write, readback check. Return `{:ok bool :text str}`."
  [socket-key sid values]
  (let [rev (get-in @state/*state [:clone-ui socket-key :values :diag :fpga-rev])
        {:keys [raw error]} (fpgasid-read-sid! socket-key sid rev)]
    (if error
      {:ok false :text error}
      (let [{:keys [plan regs error]}
            (fs-plan/try-write-plan (fpgasid-base socket-key) sid
                                    {:set values :old raw :fpga-rev rev})]
        (if error
          {:ok false :text (format "SID %d: %s" sid error)}
          (let [r (fpgasid-run! socket-key (format "writing FPGASID SID %d registers" sid) plan)]
            (if-not (:ok r)
              (do (state/clone-ui-update!
                   update-in [socket-key :values :raw] dissoc sid)
                  {:ok false
                   :text (format "SID %d write failed: %s. Press READ." sid (plan-error r))})
              (let [{:keys [ok mismatches unverified]} (fs-plan/verify-write (:by-tag r) regs)
                    after (merge raw (fs-plan/raw-from-result (:by-tag r) :post))]
                (state/clone-ui-update! assoc-in [socket-key :values :raw sid] after)
                (when (and ok (contains? values :digifix))
                  (state/clone-ui-update! assoc-in [socket-key :values :digifix sid]
                                          (:digifix values)))
                (if ok
                  {:ok true
                   :text (str (format "SID %d applied" sid)
                              (if (seq unverified)
                                ", Digifix value unverified (no readback)."
                                " and verified."))}
                  {:ok false
                   :text (format "SID %d readback differs: %s." sid
                                 (string/join "; " (map register-text mismatches)))})))))))))

(defmethod handle :fpgasid-read [{:keys [socket]}]
  (when (clone-gate-open? :fpgasid socket)
    (clone-run! socket #(fpgasid-read! socket))))

(defmethod handle :fpgasid-stage [{:keys [socket sid item] value :fx/event}]
  (let [v (fs-plan/coerce-input item value)]
    (when (and (some? v) (nil? (fs-plan/value-error sid item v)))
      (state/clone-ui-update! assoc-in [socket :staged sid item] v))))

(defmethod handle :fpgasid-revert [{:keys [socket]}]
  (state/clone-ui-update! update socket dissoc :staged))

(defmethod handle :fpgasid-apply [{:keys [socket]}]
  ;; SID 1 first, stop at the first failure and keep its staged values.
  (when (clone-gate-open? :fpgasid socket)
    (let [entry (get-in @state/*state [:clone-ui socket])
          todo  (sort (fs-plan/pending (:staged entry) (get-in entry [:values :raw])))]
      (if (empty? todo)
        (do (state/clone-ui-assoc! socket :msg "No changes.") nil)
        (clone-run!
         socket
         (fn []
           (loop [[[sid values :as job] & more] todo
                  texts []]
             (if-not job
               (state/clone-ui-assoc! socket :msg (string/join "\n" texts))
               (let [{:keys [ok text]} (fpgasid-write-sid! socket sid values)
                     texts (conj texts text)]
                 (if ok
                   (do (state/clone-ui-update! update-in [socket :staged] dissoc sid)
                       (recur more texts))
                   (state/clone-ui-assoc! socket :msg (string/join "\n" texts))))))))))))


;;; PDsid, ARMSID, ARM2SID, SIDEmu, SKPico and BackSID settings

(def ^:private arm-settings
  {:label          "ARMSID"
   :items          arm-plan/items
   :values         arm-plan/values
   :read-plan      arm-plan/read-plan
   :decode-read    arm-plan/decode-read
   :try-write-plan arm-plan/try-write-plan
   :verify-write   arm-plan/verify-write})

(defn- right-channel-note
  "Return ARM2SID mode text for a SID 2 that failed an identity check of
   plan result `r`, with emulation mode read through SID 1, else nil. Call
   inside `clone-run!`."
  [socket-key sid r]
  (when (and (= 2 sid) (arm-plan/identity-failed? r))
    (let [m    (clone-plan! :arm2sid socket-key 1 (arm-plan/emulation-plan))
          text (arm-plan/right-channel-text (arm-plan/decode-memory (:by-tag m)))
          lost (when (seq (:exit-errors m))
                 (format (str "The exit block of the SID 1 mode read failed: %s. "
                              "Power cycle the SID")
                         (string/join "; " (:exit-errors m))))]
      (not-empty (string/join "\n" (remove nil? [text lost]))))))

(def ^:private arm2sid-settings
  (assoc arm-settings
         :label         "ARM2SID"
         :sid-read-plan #(arm-plan/read-plan :arm2sid %)
         :failure-note  right-channel-note))

(def ^:private item-chips
  "Chip key to the plan functions of its item table. A chip without a
   writable item has no write functions. `:items-fn` (register image to item
   table) replaces `:items`. With `:reread?` a write is verified by a second
   read and `:verify-write` takes its register image. `:line-change` refuses a
   write when a fresh read does not fit the stored one, `:write-notes` adds
   warnings to a write message and `:target` names what was written.
   `:sid-read-plan` (fn of the SID number) replaces `:read-plan`,
   `:failure-note` adds a text to a failed read."
  {:armsid  arm-settings
   :arm2sid arm2sid-settings
   :pdsid   {:label       "PDsid"
             :items       pd-plan/items
             :values      pd-plan/values
             :read-plan   pd-plan/read-plan
             :decode-read pd-plan/decode-read}
   :sidemu  {:label          "SIDEmu"
             :items          se-plan/items
             :values         se-plan/values
             :read-plan      se-plan/read-plan
             :decode-read    se-plan/decode-read
             :try-write-plan se-plan/try-write-plan
             :verify-write   se-plan/verify-write}
   :skpico  {:label          "SKPico"
             :items-fn       sk-plan/items-for
             :values         sk-plan/values
             :read-plan      sk-plan/read-plan
             :decode-read    sk-plan/decode-read
             :try-write-plan sk-plan/try-write-plan
             :verify-write   sk-plan/verify-write
             :reread?        true
             :line-change    sk-plan/line-change
             :write-notes    sk-plan/write-notes
             :target         "Profile"}
   :backsid {:label       "BackSID"
             :items       bs-plan/items
             :values      bs-plan/values
             :read-plan   bs-plan/read-plan
             :decode-read bs-plan/decode-read}})

(defn- chip-items
  "Return item table of `chip-key` for register image `image`, nil for
   a chip without one."
  [chip-key image]
  (let [{:keys [items items-fn]} (item-chips chip-key)]
    (if items-fn (items-fn image) items)))

(defn- setting-sids
  "Return the SID numbers that hold settings: both channels of a dual
   ARM2SID, else SID 1."
  [chip-key socket-key]
  (if (= :arm2sid chip-key)
    (s-clone/sids-of-socket (:config @state/*state) socket-key)
    [1]))

(defn- chip-read-sid!
  "Read the settings of SID `sid`. Return `{:image m}` or `{:error text}`.
   `image1` is the SID 1 image of `socket-key` when known, an ARM2SID SID 2
   without a config endpoint is refused from its map before any bus access."
  ([chip-key socket-key sid] (chip-read-sid! chip-key socket-key sid nil))
  ([chip-key socket-key sid image1]
  (let [{:keys [read-plan sid-read-plan decode-read failure-note]}
        (item-chips chip-key)
        plan (if sid-read-plan (sid-read-plan sid) (read-plan))
        text (when (= :arm2sid chip-key) (arm2sid-cs2-refusal socket-key sid image1))
        r    (if text {:ok false} (clone-plan! chip-key socket-key sid plan))
        res  (cond
               text      {:error text}
               (:ok r)   (decode-read (:by-tag r))
               :else     (let [note (when failure-note (failure-note socket-key sid r))]
                           {:error (cond-> (plan-error r) note (str "\n" note))}))]
    (when (contains? (:image res) :u64)
      (state/clone-ui-assoc! socket-key :u64fw (:u64 (:image res))))
    res)))

(defn- chip-read!
  "Read settings of every SID into the :values of `socket-key`. Stop at
   first failure and keep the SIDs read before it. Call inside
   `clone-run!`."
  [chip-key socket-key]
  (loop [[sid & more] (setting-sids chip-key socket-key)
         raws         {}]
    (let [{:keys [image error]} (when sid (chip-read-sid! chip-key socket-key sid (get raws 1)))]
      (if image
        (recur more (assoc raws sid image))
        (do (state/clone-ui-update!
             update socket-key
             (fn [e] (if (seq raws)
                       (assoc e :values {:raw raws})
                       (dissoc e :values))))
            (state/clone-ui-assoc!
             socket-key
             :msg (if error
                    (format "SID %d read failed: %s" sid error)
                    (str (:label (item-chips chip-key)) " read."))))))))

(defn- chip-verify!
  "Judge successful write result `r` of bytes `want` on top of
   register image `image`, by a second read for a `:reread?` chip. Return the
   `:verify-write` map, or `{:error text}` when a second read fails."
  [chip-key socket-key sid image r want]
  (let [{:keys [reread? verify-write]} (item-chips chip-key)]
    (if reread?
      (let [{after :image error :error} (chip-read-sid! chip-key socket-key sid)]
        (if error
          {:error error}
          (verify-write after want)))
      (verify-write image (:by-tag r) want))))

(defn- chip-write-sid!
  "Write the items of `wishes` to SID `sid`: fresh read, guarded write,
   readback check. Return `{:ok bool :text str}`."
  [chip-key socket-key sid wishes]
  (let [{:keys [try-write-plan line-change write-notes target]} (item-chips chip-key)
        target   (or target (format "SID %d" sid))
        raw-path [socket-key :values :raw]
        before   (get-in @state/*state (into [:clone-ui] (conj raw-path sid)))
        {:keys [image error]} (chip-read-sid! chip-key socket-key sid
                                              (get-in @state/*state
                                                      (into [:clone-ui] (conj raw-path 1))))
        dualsid?(true? (get-in @state/*state [:config socket-key :dualsid]))
        noted    (fn [after text]
                   (string/join "\n" (cons text (when write-notes
                                                  (write-notes after wishes dualsid?)))))
        lost     (fn [text]
                   (state/clone-ui-update! update-in raw-path dissoc sid)
                   {:ok false :text (noted nil (str text ". Press READ."))})]
    (if error
      {:ok false :text (format "SID %d read failed: %s" sid error)}
      (let [_ (state/clone-ui-update! assoc-in (conj raw-path sid) image)
            {:keys [plan want error]} (if-let [m (when line-change
                                                   (line-change before image))]
                                        {:error m}
                                        (try-write-plan image wishes))]
        (if error
          {:ok false :text (format "%s: %s" target error)}
          (let [r (clone-plan! chip-key socket-key sid plan)]
            (if-not (:ok r)
              (lost (format "%s write failed: %s" target (plan-error r)))
              (let [{:keys [ok after mismatches error]}
                    (chip-verify! chip-key socket-key sid image r want)]
                (if error
                  (lost (format "%s verify read failed: %s" target error))
                  (do
                    (state/clone-ui-update! assoc-in (conj raw-path sid) after)
                    {:ok   ok
                     :text (noted after
                                  (if ok
                                    (format "%s applied and verified." target)
                                    (format "%s readback differs: %s." target
                                            (string/join "; " mismatches))))}))))))))))

(defn- clone-read-on-open!
  "Read chip settings when the gate is open and capabilities of SID 1
   are usable. Call inside `clone-run!`, after the capability read."
  [chip-key socket-key]
  (let [caps (get-in @state/*state [:clone-ui socket-key :caps 1])
        gate (s-clone/gate-view (assoc (clone-ctx chip-key socket-key) :caps caps))]
    (when (and (:ok gate) (s-clone/caps-usable? caps))
      (cond
        (= :fpgasid chip-key) (fpgasid-read! socket-key)
        (item-chips chip-key) (chip-read! chip-key socket-key)))))

(defmethod handle :clone-settings-read [{:keys [section socket]}]
  (when (and (item-chips section) (clone-gate-open? section socket))
    (clone-run! socket #(chip-read! section socket))))

(defmethod handle :clone-settings-stage [{:keys [section socket sid item] value :fx/event}]
  (when-let [table (chip-items section (get-in @state/*state
                                               [:clone-ui socket :values :raw sid]))]
    (let [v (items/coerce-input table item value)]
      (when (and (some? v) (nil? (items/value-error table item v)))
        (state/clone-ui-update! assoc-in [socket :staged sid item] v)))))

(defmethod handle :clone-settings-defaults [{:keys [section socket]}]
  (let [{:keys [values]} (item-chips section)
        raws  (get-in @state/*state [:clone-ui socket :values :raw])
        table (chip-items section (get raws 1))
        todo  (into {} (keep (fn [[sid image]]
                               (when-let [d (not-empty (items/defaults table (values image)))]
                                 [sid d])))
                    raws)]
    (when (seq raws)
      (state/clone-ui-update! update socket
                              #(-> (if (empty? todo) (dissoc % :staged) (assoc % :staged todo))
                                   (assoc :msg (if (empty? todo)
                                                 "Settings are at their defaults."
                                                 "Defaults filled in, press APPLY LIVE to write them.")))))))

(defmethod handle :clone-settings-revert [{:keys [socket]}]
  (state/clone-ui-update! update socket dissoc :staged))

(defmethod handle :clone-settings-apply [{:keys [section socket]}]
  ;; SID 1 first, stop at the first failure and keep its staged values.
  (let [{:keys [values try-write-plan]} (item-chips section)]
    (when (and try-write-plan (clone-gate-open? section socket))
      (let [entry (get-in @state/*state [:clone-ui socket])
            table (chip-items section (get-in entry [:values :raw 1]))
            todo  (sort (items/pending table values (:staged entry)
                                       (get-in entry [:values :raw])))]
        (if (empty? todo)
          (do (state/clone-ui-assoc! socket :msg "No changes.") nil)
          (clone-run!
           socket
           (fn []
             (loop [[[sid wishes :as job] & more] todo
                    texts []]
               (if-not job
                 (state/clone-ui-assoc! socket :msg (string/join "\n" texts))
                 (let [{:keys [ok text]} (chip-write-sid! section socket sid wishes)
                       texts (conj texts text)]
                   (if ok
                     (do (state/clone-ui-update! update-in [socket :staged] dissoc sid)
                         (recur more texts))
                     (state/clone-ui-assoc! socket :msg (string/join "\n" texts)))))))))))))

;;; TESID settings
;; Write only: staged in the form and sent all at once.

(defn- tesid-resend!
  "Send the last sent TESID settings of `socket-key` again after a type
   change, which may reset them (TherapSID sends the filter mode after each
   model change). Call inside `clone-run!`."
  [socket-key]
  (when-let [sent (get-in @state/*state [:clone-ui socket-key :tesid-sent])]
    (let [r (clone-plan! :tesid socket-key 1 (te-plan/write-plan sent))]
      (state/clone-ui-update! update-in [socket-key :sid-msgs 1] str
                              (if (:ok r)
                                "\nFilter mode and waveforms sent again."
                                (str "\nSending filter mode and waveforms again failed: "
                                     (plan-error r)))))))

(defmethod handle :tesid-stage [{:keys [socket item] value :fx/event}]
  (when-let [{:keys [labels]} (first (filter #(= item (:id %)) te-plan/items))]
    (let [i (.indexOf ^java.util.List labels value)]
      (when (<= 0 i)
        (state/clone-ui-update! assoc-in [socket :tesid-staged item] i)))))

(defmethod handle :tesid-apply [{:keys [section socket]}]
  (when (and (= :tesid section) (clone-gate-open? section socket))
    (let [values (s-tesid/shown-values (get-in @state/*state [:clone-ui socket]))]
      (clone-run!
       socket
       (fn []
         (let [r (clone-plan! :tesid socket 1 (te-plan/write-plan values))]
           (if (:ok r)
             (do (state/clone-ui-update! update socket
                                         #(-> % (assoc :tesid-sent values) (dissoc :tesid-staged)))
                 (state/clone-ui-assoc! socket :msg "TESID settings sent, not verified."))
             (state/clone-ui-assoc! socket :msg (str "TESID write failed: " (plan-error r))))))))))
