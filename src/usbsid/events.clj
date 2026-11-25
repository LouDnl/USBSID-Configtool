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
   [usbsid.config-model :as model]
   [usbsid.state :as state]
   [usbsid.driver :as driver]
   [usbsid.ini-io :as ini-io]
   [usbsid.midi.patchio :as patchio]
   [usbsid.midi.session :as midi-session]
   [usbsid.ui.dialogs :as dialogs]
   [usbsid.ui.sections.midi :as s-midi]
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
  (state/set-section! section))

(defmethod handle :refresh [_]
  (try
    (swap! state/*state update :app-nonce (fnil inc 0))
    (catch Exception e
      (severe (str "Exception during dev/refresh-app: " (.getMessage e)) e))))

(defn config-change-plan
  "Ordered steps for one config change, given the `:connection` map.
   Always update UI state first. Add the board write after it only for a
   connected v0.7+ board: a re-read after the write wins over the UI value."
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

(defmethod handle :connect [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/connect!))

(defmethod handle :disconnect [{:keys [key]}]
  (when key (handle {:event/type :popup-hide :key key}))
  (driver/disconnect!))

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

(defmethod handle :export-ini [_]
  (let [s    @state/*state
        fc   (doto (FileChooser.)
               (.setTitle "Save Configuration as INI")
               (.setInitialFileName "USBSID-Pico-cfg.ini")
               (-> .getExtensionFilters (.add (ini-ext-filter))))
        file (.showSaveDialog fc nil)]
    (when file
      (let [ini (ini-io/config->ini
                 (:config s)
                 (get-in s [:connection :fw-version]))]
        (spit file ini)
        (swap! state/*state assoc-in [:connection :config-status] :exportini)
        (state/log! (str "Config exported to " (.getName file)))))))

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
        (state/log! (str "Config imported from " (.getName file)))))))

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
  "The PSK control reached from the source node of `event`, nil when absent."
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
  "Fill the staged form from the board map in state :net. Clear errors."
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

(defmethod handle :net-read [_]
  (net-run!
   (fn []
     (if (map? (deref (driver/read-net!)))
       (do (net-fill-form!) (state/net-ui-assoc! :msg "Network config read."))
       (state/net-ui-assoc! :msg "Network read failed.")))))

(defn net-apply-staged!
  "Send the apply form (a PSK, when set, is inside it) to the board, then
   refill the form. The form stays in this call only. Return nil."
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
      (let [{:keys [errors confirm?] none? :empty?} (s-net/apply-decision board uif psk)
            go (fn []
                 (clear-psk! field)
                 (net-apply-staged! (:form (s-net/staged->form uif psk))))]
        (cond
          (seq errors) (state/net-ui-assoc! :errors errors :msg "Fix the marked fields.")
          none?        (state/net-ui-assoc! :errors {} :msg "No changes.")
          confirm?     (do (state/net-ui-assoc! :errors {} :msg nil)
                           (dialogs/confirm! "Apply network" s-net/apply-confirm-text go))
          :else        (do (state/net-ui-assoc! :errors {} :msg nil)
                           (go)))))))

(defmethod handle :net-forget [{:keys [fx/event]}]
  (let [field (psk-field event)]
    (dialogs/confirm!
     "Forget network" s-net/forget-confirm-text
     (fn []
       (clear-psk! field)
       (net-run!
        (fn []
          (deref (driver/forget-net!))
          (net-fill-form!)
          (state/net-ui-assoc! :msg "Network settings forgotten.")))))))


