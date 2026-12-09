;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; main.clj (Configtool)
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

(ns usbsid.ui.main
  "Head view, on top, big boss"
  (:require
   [cljfx.api :as fx]
   [clojure.java.io :as io]
   [clojure.string :as string]
   [usbsid.boards :as boards]
   [usbsid.state :as state :refer [log!]]
   [usbsid.ui.css :as css]
   [usbsid.ui.sections.common :as common]
   [usbsid.ui.sections.sockets :as s-sockets]
   [usbsid.ui.sections.clock :as s-clock]
   [usbsid.ui.sections.leds :as s-leds]
   [usbsid.ui.sections.features :as s-features]
   [usbsid.ui.sections.sid-tests :as s-tests]
   [usbsid.ui.sections.debug :as s-debug]
   [usbsid.ui.sections.welcome :as s-welcome]
   [usbsid.ui.sections.fpgasid :as s-fpgasid]
   [usbsid.ui.sections.armsid :as s-armsid]
   [usbsid.ui.sections.pdsid :as s-pdsid]
   [usbsid.ui.sections.sidemu :as s-sidemu]
   [usbsid.ui.sections.skpico :as s-skpico]
   [usbsid.ui.sections.backsid :as s-backsid]
   [usbsid.ui.sections.tesid :as s-tesid]
   [usbsid.ui.sections.midi :as s-midi]
   [usbsid.ui.sections.network :as s-net]
   [usbsid.window-prefs :as w-prefs])
  (:import
   [javafx.application Platform]
   [javafx.beans.value ChangeListener]
   [javafx.scene.image Image]
   [javafx.scene.control TextArea #_SplitPane]
   [javafx.scene.layout VBox Priority]))


;;; State startup/shutdown refs

(def signalled (promise))
(def stopped   (promise))


;;; Here be stuffs

(def nav-items
  [{:key :welcome   :label "WELCOME"}
   {:key :sockets   :label "SOCKETS"}
   {:key :clock     :label "CLOCK"}
   {:key :leds      :label "LEDS"}
   {:key :features  :label "FEATURES"}
   {:key :midi      :label "MIDI"}
   {:key :network   :label "NETWORK"}
   {:key :sid-tests :label "SID TESTS"}
   {:key :debug     :label "DEBUG"}])

(def sid-nav-items
  [{:key :fpgasid   :label "FPGASID"}
   {:key :armsid    :label "ARMSID"}
   {:key :arm2sid   :label "ARM2SID"}
   {:key :pdsid     :label "PDSID"}
   {:key :skpico    :label "SKPICO"}
   {:key :backsid   :label "BACKSID"}
   {:key :sidemu    :label "SIDEMU"}
   {:key :tesid     :label "TESID"}])

(defn- logo-image
  "Well what do you think it is?"
  []
  (try (Image. (str (io/resource "usbsid-configtool-logo.png")))
       (catch Exception _ nil)))

(defn- icon-image
  "It's so smol!"
  []
  (try (Image. (str (io/resource "usbsid-configtool-icon-flat.png")))
       (catch Exception _ nil)))


;;; Here be what you see

(defn board-list-cell
  "Row of the board dropdown, greyed and disabled on an unreadable serial."
  [board]
  (cond-> {:text    (:label board)
           :disable (not (boards/selectable? board))}
    (not (boards/selectable? board)) (assoc :opacity 0.4)))

(defn board-button-cell
  "Short label of the closed board picker."
  [board]
  {:text (:short-label board)})

(defn- board-picker
  "Pick the board CONNECT opens, locked while connected."
  [{:keys [detected selected]} connected?]
  (let [board (boards/selected-board detected selected)]
    {:fx/type   :v-box
     :spacing   2
     :alignment :center-left
     :children
     [{:fx/type     :label
       :text        "BOARD"
       :style-class "c64-subtitle-text"}
      (cond-> {:fx/type          :combo-box
               :style-class      ["combo-box" "c64-combo-box" "c64-combo-box-board"]
               :items            detected
               :value            board
               :prompt-text      "choose a board"
               :button-cell      board-button-cell
               :cell-factory     {:fx/cell-type :list-cell
                                  :describe     board-list-cell}
               :on-value-changed {:event/type :board-selected}
               :on-showing       {:event/type :boards-refresh}
               :disable          connected?}
        board (assoc :tooltip {:fx/type :tooltip
                               :text    (:label board)}))]}))

(defn- connection-controls
  "Connection status above the CONNECT and DISCONNECT buttons. DISCONNECT
  also cancels the wait for a board, flagged by `waiting?`. `choose?` disables
  CONNECT until a board is picked."
  [connected? waiting? choose?]
  {:fx/type   :v-box
   :spacing   4
   :alignment :center-right
   :padding   {:top    4
               :right  0
               :bottom 4
               :left   0}
   :children
   [{:fx/type     :label
     :alignment   :center
     :max-width   Double/MAX_VALUE
     :text        (if connected? "** CONNECTED **" "** DISCONNECTED **")
     :style-class (if connected? "c64-status-connected" "c64-status-disconnected")}
    {:fx/type :h-box
     :spacing 6
     :children
     [{:fx/type     :button
       :text        "CONNECT"
       :on-action   {:event/type :connect}
       :disable     (or connected? choose?)
       :style-class (if connected? "c64-button" "c64-button-primary")}
      {:fx/type     :button
       :text        "DISCONNECT"
       :on-action   {:event/type :disconnect}
       :disable     (not (or connected? waiting?))
       :style-class (if connected? "c64-button-primary" "c64-button")}]}]})

(defn title-bar-right
  "Right side of the title bar. A board picker joins the connection controls
  with more than one board detected."
  [{:keys [connection boards reconnect]}]
  (let [connected? (= :connected (:status connection))
        choose?    (and (not connected?)
                        (boards/choice-needed? (:detected boards)
                                               (:selected boards)))
        controls   (connection-controls connected? (some? reconnect)
                                                  choose?)]
    (if (boards/picker-visible? (:detected boards))
      {:fx/type   :h-box
       :spacing   12
       :alignment :center-right
       :children  [(board-picker boards connected?) controls]}
      controls)))

(defn title-bar
  "Title shmitle, who cares!?"
  [{:keys [connection] :as props}]
  (let [cfgstatus (:config-status connection)
        fw-ver    (:fw-version connection)
        pcb-ver   (:pcb-version connection)]
    {:fx/type     :border-pane
     :style-class "c64-title-bar"
     :left
     {:fx/type   :h-box
      :spacing   10
      :alignment :center-left
      :children
      [(if-let [img (logo-image)]
         {:fx/type        :image-view
          :image          img
          :fit-height     40
          :preserve-ratio true}
         {:fx/type :pane})
       {:fx/type :v-box
        :spacing 2
        :children
        [{:fx/type     :label
          :text        " USBSID-Configuration Tool" ; ISSUE: This is not neatly ligned out yet
          :style-class "c64-title-text"}
         {:fx/type     :label
          :text        (format "  v%s | %s | %s"
                               (string/trim-newline (slurp (io/resource ".version")))
                               (if fw-ver (str "FW: v" fw-ver) "FW: ---")
                               (if pcb-ver (str "PCB: v" pcb-ver) "PCB: ---"))
          :style-class "c64-subtitle-text"}
         {:fx/type     :label
          :alignment   :center-left
          :text        (case cfgstatus
                         :loaded    "  Config loaded!"
                         :confirmed "  Config confirmed!"
                         :written   "  Config written!"
                         :saved     "  Config saved!"
                         :exportini "  Config exported to ini!"
                         :importini "  Config imported from ini!"
                         :applied   "  Config applied!"
                         "")
          :style-class (case cfgstatus
                         :loaded    "c64-config-loaded"
                         :confirmed "c64-config-confirmed"
                         :written   "c64-config-written"
                         :saved     "c64-config-saved"
                         :exportini "c64-config-exported"
                         :importini "c64-config-imported"
                         :applied   "c64-config-applied"
                         "c64-subtitle-text")}]}]}
     :right (title-bar-right props)}))

(defn warning-banner
  "Well that's what you get for messing with me!"
  []
  {:fx/type   :h-box
   :spacing   12
   :alignment :center
   :padding   {:top    6
               :right  8
               :bottom 6
               :left   8}
   :children
   [{:fx/type     :v-box
     :style-class "c64-warning-banner"
     :alignment   :center
     :spacing     0
     :children
     [{:fx/type     :label
       :text        "!!! CONFIGURATION NEEDS VERIFICATION !!!"
       :style-class ["c64-warning-text" "c64-text-wrap"]}
      {:fx/type     :label
       :text        "!!! SOCKET POWER IS DISABLED UNTIL CONFIRMED !!!"
       :style-class ["c64-warning-text" "c64-text-wrap"]}
      {:fx/type     :button

       :text        "CONFIRM"
       :on-action   {:event/type :confirm-config}
       :wrap-text   true
       :style-class "c64-button-danger"}]}]})

(defn nav-panel
  "We navigate the stars together!"
  [{:keys [active-section connection]}]
  {:fx/type     :v-box
   :style-class "c64-nav"
   :spacing     0
   :children
   (mapv (fn [{:keys [key label]}]
           {:fx/type     :button
            :text        label
            :on-action   {:event/type :navigate
                          :section    key}
            :style-class (if (= key active-section)
                           ["c64-nav-item" "c64-nav-item-active"]
                           "c64-nav-item")})
         (into
          (s-net/visible-nav-items nav-items connection)
          (if (:dev-nonce @state/*state) ; TODO: Remove after finishing
            sid-nav-items ; TODO: Remove after finishing
            (filter ; TODO: Re-enable after removing the above
             (comp (set (vals (select-keys connection [:chipone :chiptwo]))) :key)
             sid-nav-items))))})

(defn content-panel
  "Look at me, I can see you!"
  [{:keys [active-section config connected? connection hover-popup midi-ui
          net net-ui clone-ui tone-ui]}]
  {:fx/type      :scroll-pane
   :style-class  "c64-scroll-pane"
   :fit-to-width true
   :hbar-policy  :never
   :h-box/hgrow  :always
   :content
   (case active-section
     :sockets   (s-sockets/sockets-section {:config      config
                                            :connection  connection
                                            :hover-popup hover-popup})
     :clock     (s-clock/clock-section {:config      config
                                        :connection  connection
                                        :hover-popup hover-popup})
     :leds      (s-leds/leds-section {:config      config
                                      :hover-popup hover-popup})
     :features  (s-features/features-section {:config      config
                                              :connection  connection
                                              :hover-popup hover-popup})
     :midi      (s-midi/midi-section {:config      config
                                      :connection  connection
                                      :midi-ui     midi-ui
                                      :hover-popup hover-popup})
     :network   (s-net/network-section {:connection  connection
                                       :net-ui      net-ui
                                       :net         net
                                       :hover-popup hover-popup})
     :sid-tests (s-tests/sid-tests-section {:connected? connected?
                                                 :config     config
                                                 :tone-ui    tone-ui})
     :debug     (s-debug/debug-section {:connected? connected?})
     :welcome   (s-welcome/about-section {:connection connection})
     :fpgasid   (s-fpgasid/fpgasid-section {:config      config
                                            :connection  connection
                                            :clone-ui    clone-ui
                                            :hover-popup hover-popup})
     (:armsid :arm2sid)
     (s-armsid/armsid-section {:chip-key    active-section
                               :config      config
                               :connection  connection
                               :clone-ui    clone-ui
                               :hover-popup hover-popup})
     :pdsid     (s-pdsid/pdsid-section {:config      config
                                        :connection  connection
                                        :clone-ui    clone-ui
                                        :hover-popup hover-popup})
     :sidemu    (s-sidemu/sidemu-section {:config      config
                                          :connection  connection
                                          :clone-ui    clone-ui
                                          :hover-popup hover-popup})
     :skpico    (s-skpico/skpico-section {:config      config
                                          :connection  connection
                                          :clone-ui    clone-ui
                                          :hover-popup hover-popup})
     :backsid   (s-backsid/backsid-section {:config      config
                                            :connection  connection
                                            :clone-ui    clone-ui
                                            :hover-popup hover-popup})
     :tesid     (s-tesid/tesid-section {:config      config
                                        :connection  connection
                                        :clone-ui    clone-ui
                                        :hover-popup hover-popup})
     {:fx/type     :label
      :text        "Select a section"
      :style-class "c64-label"})})

(defn- action-buttons
  [connected? fw-line hover-popup]
  (case fw-line
    (:legacy :unknown)
    [(common/buttons :read {:hover-popup hover-popup
                            :connected?  connected?})
     (common/buttons :write {:hover-popup hover-popup
                             :connected?  connected?})
     (common/buttons :apply {:hover-popup hover-popup
                             :connected?  connected?})
     {:fx/type     :pane
      :h-box/hgrow :always}
     (common/buttons :save {:hover-popup hover-popup
                            :connected?  connected?})
     (common/buttons :save-reboot {:hover-popup hover-popup
                                   :connected?  connected?})
     (common/buttons :reload-flash {:hover-popup hover-popup
                                    :connected?  connected?})]
    ; else :v0_7+
    [(common/buttons :read {:hover-popup hover-popup
                            :connected?  connected?})
     {:fx/type     :pane
      :h-box/hgrow :always}
     (common/buttons :save {:hover-popup hover-popup
                            :connected?  connected?})
     (common/buttons :save-reboot {:hover-popup hover-popup
                                   :connected?  connected?})
     (common/buttons :reload-flash {:hover-popup hover-popup
                                    :connected?  connected?})]))

(defn action-bar
  "Are you getting any!?"
  [{:keys [connected? fw-line hover-popup]}]
  {:fx/type :v-box
   :spacing 0
   :padding {:top    3
             :right  0
             :bottom 3
             :left   0}
   :children
   [{:fx/type     :h-box
     :style-class "c64-hbox"
     :padding     {:top    4
                   :right  8
                   :bottom 2
                   :left   8}
     :spacing     6
     :children    (action-buttons connected? fw-line hover-popup)}
    {:fx/type     :h-box
     :style-class "c64-hbox"
     :padding     {:top    2
                   :right  8
                   :bottom 4
                   :left   8}
     :spacing     6
     :children
     [(common/buttons :save-ini {:hover-popup hover-popup})
      (common/buttons :load-ini {:hover-popup hover-popup})
      {:fx/type     :pane
       :h-box/hgrow :always}
      (common/buttons :reset-dflts {:hover-popup hover-popup
                                    :connected?  connected?})]}]})

(defn- log-text-area
  "Here be letters!"
  [{:keys [log]}]
  {:fx/type    fx/ext-on-instance-lifecycle
   :on-created (fn [^TextArea ta]
                 (VBox/setVgrow ta Priority/ALWAYS)
                 (.addListener
                  (.textProperty ta)
                  (reify ChangeListener
                    (changed [_ _ _ new-text]
                      (Platform/runLater
                       (fn [] (.positionCaret ta (count new-text))))))))
   :desc       {:fx/type     :text-area
                :style-class "c64-log-area"
                :text        (string/join "\n" log)
                :editable    false
                :wrap-text   false
                :pref-height 100
                :min-height  80}})

(defn log-panel
  "It's where the leprechauns hide"
  [{:keys [log]}]
  {:fx/type     :v-box
   :style-class "c64-log-bar"
   :spacing     0
   :children
   [{:fx/type     :label
     :padding     {:top    3
                   :right  0
                   :bottom 3
                   :left   0}
     :text        "LOG:"
     :style-class "c64-label-dim"}
    (log-text-area {:log log})]})

(defn root-view
  "In your face!"
  [{:keys [connection config active-section log hover-popup
           midi-ui net net-ui clone-ui tone-ui]
    :as   _state}]
  (let [connected?    (= :connected (:status connection))
        need-confirm? (get config :need-confirmation false)]
    {:fx/type  :stage
     :showing  true
     :title    "USBSID-Configtool"
     :on-close-request (fn [_]
                         #_(.fine @logging/logger "> Application is set to close")
                         (log! "Application is set to close")
                         (w-prefs/save-window-state)
                         (deliver signalled true))
     :on-hidden (fn [_]
                  #_(.fine @logging/logger "> Application closed")
                  (log! "Application closed")
                  (w-prefs/save-window-state)
                  (deliver stopped true))
     ;;  :min-width  900
     ;;  :min-height 650
     ;;  :width      1280
     ;;  :height     1024
     :min-width  (first  (w-prefs/fit-to-screen 1024 768))
     :min-height (second (w-prefs/fit-to-screen 1024 768))
     :icons (let [img (icon-image)] (if img [img] []))
     :scene
     {:fx/type     :scene
      :stylesheets css/stylesheets
      :root
      {:fx/type     :border-pane
       :style-class "c64-scene-root"
       :top
       {:fx/type  :v-box
        :spacing  0
        :children (cond-> [(title-bar {:connection connection
                                       :boards     (:boards _state)
                                       :reconnect  (:reconnect _state)})]
                    (and
                     need-confirm?
                     connected?) (conj (warning-banner)))}
       :center
       {:fx/type  :h-box
        :children [(nav-panel {:active-section active-section
                               :connection     connection})
                   (content-panel {:active-section active-section
                                   :config         config
                                   :connected?     connected?
                                   :connection     connection
                                   :hover-popup    hover-popup
                                   :midi-ui        midi-ui
                                   :net            net
                                   :net-ui         net-ui
                                   :clone-ui       clone-ui
                                   :tone-ui        tone-ui})]}
       :bottom
       {:fx/type  :v-box
        :spacing  0
        :children [(action-bar {:connected?  connected?
                                :fw-line     (:fw-line connection)
                                :hover-popup hover-popup})
                   {:fx/type     log-panel
                    :log         log
                    :v-box/vgrow :always}]}}}}))
