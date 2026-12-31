;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; network.clj (Configtool)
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

(ns usbsid.ui.sections.network
  "NETWORK section: WiFi or USB network, NSD, discovery, Bluetooth NSD and status"
  (:require
   [clojure.string :as string]
   [usbsid.config-model :as model]
   [usbsid.net :as net]
   [usbsid.ui.widgets :as w]))


;;; Pure helpers

(def ^:private address-keys
  "Form keys of the USB network address settings."
  [:usbnet-ip-mode :static-ip :netmask :gateway])

(defn nav-visible?
  "True when the NETWORK nav item is shown: a board reports network
   support."
  [connection]
  (model/supports? connection :net))

(defn visible-nav-items
  "Nav items without the :network entry unless it is visible."
  [items connection]
  (if (nav-visible? connection)
    items
    (vec (remove #(= :network (:key %)) items))))

(defn net-reason
  "Why the network controls are blocked, nil when usable. Return one of
   :disconnected, :unsupported."
  [connection]
  (cond
    (not= :connected (:status connection))  :disconnected
    (not (model/supports? connection :net)) :unsupported
    :else                                   nil))

(defn reason-text
  "Text for a reason keyword, nil for nil."
  [reason]
  (case reason
    :disconnected "Connect a board to use the network controls."
    :unsupported  "Firmware built without network support."
    nil))

(defn board->form
  "Staged form map for a board map from `usbsid.net/parse-netcfg`. The PSK
   is never part of it. Its port is kept as text for the text field. A USB
   network build (:usbnet-build) gets address fields instead of WiFi ones."
  [board]
  (let [shared {:hostname  (:hostname board)
                :port-text (some-> (:port board) str)
                :nsd       (boolean (:nsd board))
                :discovery (boolean (:discovery board))}]
    (if (:usbnet-build board)
      (merge shared (select-keys board address-keys))
      (assoc shared
             :ssid (:ssid board)
             :wifi (boolean (:wifi board))))))

(defn parse-port
  "Port number for a text, nil unless the text is 1 to 9 digits."
  [text]
  (when (and (string? text) (re-matches #"\d{1,9}" (string/trim text)))
    (Long/parseLong (string/trim text))))

(defn staged->form
  "Build a `usbsid.net/apply-plan` form from the staged UI form and
   PSK text. Return {:form f :errors e}. The PSK is part of :form only when
   not blank. Messages in :errors never hold a value."
  [ui-form psk]
  (let [port   (parse-port (:port-text ui-form))
        port-e (when (and (some? (:port-text ui-form)) (nil? port))
                 {:port "port must be a number"})
        form   (cond-> (select-keys ui-form (into [:ssid :hostname :wifi :nsd :discovery]
                                                  address-keys))
                 (some? port)                 (assoc :port port)
                 (not (string/blank? psk))    (assoc :psk psk))]
    {:form   form
     :errors (merge (net/form-errors form) port-e)}))

(defn wifi-change?
  "True when a plan holds a frame for SSID, PSK or WiFi enable."
  [plan]
  (boolean (some #(contains? #{net/cmd-set-ssid net/cmd-set-psk net/cmd-wifi-enable}
                             (first %))
                 plan)))

(defn address-change?
  "True when a plan holds a USB network address frame."
  [plan]
  (boolean (some #(contains? #{net/cmd-usbnet-ip-mode net/cmd-usbnet-static}
                             (first %))
                 plan)))

(def apply-confirm-text
  (str "The change touches the WiFi settings.\n"
       "The board may drop its WiFi link and reconnect.\n"
       "Apply the changes?"))

(def address-confirm-text
  (str "This changes the USB network address.\n"
       "Players connected over the network are disconnected.\n"
       "Apply the changes?"))

(defn apply-decision
  "Decide an APPLY from board map, staged UI form and PSK text.
   Return {:errors m} for invalid input, else {:labels v :confirm? b
   :confirm-text s :empty? b}. Labels hold no values, plan itself is not
   returned."
  [board ui-form psk]
  (let [{:keys [form errors]} (staged->form ui-form psk)]
    (if (seq errors)
      {:errors errors}
      (let [plan (net/apply-plan board form)]
        {:labels       (mapv net/frame-label plan)
         :confirm?     (or (wifi-change? plan) (address-change? plan))
         :confirm-text (cond
                         (wifi-change? plan)    apply-confirm-text
                         (address-change? plan) address-confirm-text)
         :empty?       (empty? plan)}))))

(def forget-confirm-text
  "Forget the stored WiFi credentials and network settings on the board?")

(def usbnet-forget-confirm-text
  (str "Reset hostname, NSD and USB network address settings of the board to "
       "defaults? USB network on/off is kept."))

(defn usbnet-toggle-change?
  "True when switch position `on?` differs from board map `board`."
  [board on?]
  (and (some? board) (not= (boolean on?) (boolean (:usbnet board)))))

(defn usbnet-confirm-text
  "Confirm text for switching USB network on or off."
  [on?]
  (str "Switch USB network " (if on? "on" "off") "?\n"
       "Board saves its network settings and reboots at once.\n"
       "Edits you have not applied are lost."))

(def wifi-note
  "Disabling WiFi takes effect after a reboot.")

(def psk-note
  "The stored PSK cannot be read back. Leave empty to keep it.")

(defn status-text
  "One line for the status block from a board map, nil board gives a hint."
  [board]
  (if-not board
    "Not read yet. Press READ."
    (let [st  (:status board)
          ip  (:ip board)
          yn  (fn [v] (case v true "up" false "down" "n/a"))]
      (format "Link: %s | NSD session: %s | RSSI: %s | IP: %s"
              (yn (:link-up st))
              (case (:session-active st) true "active" false "idle" "n/a")
              (if (some? (:rssi st)) (str (:rssi st) " dBm") "n/a")
              (or (:ip ip) (some-> (:state ip) name) "n/a")))))


;;; Descriptions and popups

(def intro-text
  (str "WiFi, NSD and Bluetooth settings of the board. They are kept in their "
       "own flash area, separate from the main config: SAVE CFG, WRITE CFG and "
       "the INI files do not cover them. STATUS (link, NSD session, signal, IP) "
       "updates only when you press READ."))

(def wifi-desc
  "The WiFi network the board joins. The PSK is the WiFi password.")

(def nsd-desc
  (str "NSD (Network SID Device) lets players on your network send SID data "
       "to this board over WiFi. Discovery announces the board on the "
       "network so players can find it."))

(def bt-desc
  "NSD over Bluetooth. Switching it applies and saves at once, no APPLY needed.")

(def actions-desc
  (str "READ, APPLY and FORGET act on the WiFi and NSD settings below. "
       "Bluetooth switches by itself."))

(def read-hover
  (str "READ NETWORK:\nread the stored WiFi, NSD and Bluetooth settings, the "
       "link status and the IP address from the board into the fields below. "
       "Also refreshes the STATUS values: STATUS updates only on READ. "
       "Discards edits you have not applied."))

(def apply-hover
  (str "APPLY NETWORK:\nsend the edited WiFi and NSD fields to the board, "
       "save them to its flash and apply them. Only changed fields are sent. "
       "The PSK is sent only when you typed one. Needs a READ first."))

(def forget-hover
  (str "FORGET NETWORK:\nreset the WiFi credentials, hostname and NSD "
       "settings on the board to defaults and save that to flash. Asks to "
       "confirm first."))

(def wifi-toggle-hover
  "Switch the board's WiFi on or off. Takes effect on APPLY. Switching WiFi off needs a reboot.")

(def nsd-toggle-hover
  "Allow players on the network to stream SID data to this board. Takes effect on APPLY.")

(def discovery-toggle-hover
  "Announce this board on the network so players can find it by name. Takes effect on APPLY.")

(def bt-toggle-hover
  "Switch NSD over Bluetooth on or off. Applied and saved at once.")


;;; USB network texts

(def usbnet-intro-text
  (str "USB network and NSD settings of a board. They are kept in their "
       "own flash area, separate from main config: SAVE CFG, WRITE CFG and "
       "INI files do not cover them. STATUS (link, NSD session, IP) "
       "updates only when you press READ."))

(def usbnet-desc
  (str "A network connection over USB cable (CDC-NCM): players reach the "
       "board by IP address. Switching it on or off saves and reboots."))

(def usbnet-warnings
  "Warnings of USB NETWORK block, one label each."
  ["Every board uses 192.168.65.1 in DHCP server mode: enable USB network on one board per computer."
   "192.168.65.0/24 may clash with Docker Desktop."
   "Flashing firmware with another build date switches USB network off."])

(def ip-mode-descs
  "Description per USB network IP mode."
  {net/mode-dhcp-server "Board is 192.168.65.1 and hands an address to this computer only. Do not bridge USB network into a LAN."
   net/mode-static      "Board uses addresses below. Needs host routing, proxy ARP or a bridge."
   net/mode-dhcp-client "Board asks a LAN for an address. Needs a host bridge from USB network to that LAN."})

(def usbnet-nsd-desc
  (str "NSD (Network SID Device) lets players send SID data to this board "
       "over USB network. Discovery announces it on that "
       "network for players to find."))

(def usbnet-actions-desc
  (str "READ, APPLY and FORGET act on USB network and NSD settings below. "
       "On/off switch acts by itself."))

(def usbnet-read-hover
  (str "READ NETWORK:\nread stored USB network and NSD settings, link status "
       "and IP address from the board into fields below. Also refreshes "
       "STATUS values: STATUS updates only on READ. "
       "Discards edits you have not applied."))

(def usbnet-apply-hover
  (str "APPLY NETWORK:\nsend edited address, hostname and NSD fields to "
       "board, save them to its flash and apply them. Only changed fields "
       "are sent. Needs a READ first."))

(def usbnet-forget-hover
  (str "FORGET NETWORK:\nreset hostname, NSD and USB network address "
       "settings of the board to defaults and save them to flash. On/off "
       "switch is kept. Asks to confirm first."))

(def usbnet-toggle-hover
  "Switch USB network on or off. Board saves and reboots at once.")

(def ip-mode-hover
  "How board gets its address on USB network. Takes effect on APPLY.")


;;; Section

(defn- text-row
  [label k value off? errors extra]
  (w/c64-form-row
   label
   {:fx/type          :h-box
    :style-class      "c64-hbox"
    :spacing          6
    :children
    [(merge {:fx/type         :text-field
             :style-class     "c64-text-field"
             :text            (or value "")
             :disable         off?
             :on-text-changed {:event/type :net-edit :key k}}
            extra)
     (w/c64-label (or (get errors k) "")
                  {:style-class ["c64-warning-text" "c64-text-wrap"]})]}))

(defn- toggle-row
  [hover-popup label k value off? hover-text]
  (w/c64-form-row
   label
   (w/c64-hover hover-popup [:net k] hover-text
                (w/c64-toggle (boolean value)
                              {:event/type :net-toggle :key k}
                              :disabled off?))))

(defn- psk-row
  "Write-only PSK row. Its field has no :text prop: its control owns the
   value. A blocked section shows a disabled text field instead, which
   replaces the node and drops any typed value."
  [off? errors]
  (w/c64-form-row
   "PSK (WiFi password)"
   {:fx/type     :h-box
    :style-class "c64-hbox"
    :spacing     6
    :children
    [(if off?
       {:fx/type :text-field :style-class "c64-text-field" :disable true :text ""}
       {:fx/type     :password-field
        :id          "net-psk"
        :style-class "c64-text-field"
        :prompt-text "write-only"})
     (w/c64-label (or (get errors :psk) "")
                  {:style-class ["c64-warning-text" "c64-text-wrap"]})]}))

(defn- status-rows
  "STATUS block: one row per value, no signal row without `rssi?`."
  [board rssi?]
  (let [st (:status board)
        ip (:ip board)
        yn (fn [v t f] (case v true t false f "n/a"))]
    (if-not board
      [(w/c64-label "Not read yet. Press READ." {:dim true})]
      (filterv
       some?
       [(w/c64-form-row "Link" (w/c64-label (yn (:link-up st) "up" "down")))
        (w/c64-form-row "NSD session"
                        (w/c64-label (yn (:session-active st) "active" "idle")))
        (when rssi?
          (w/c64-form-row "Signal (RSSI)"
                          (w/c64-label (if (some? (:rssi st))
                                         (str (:rssi st) " dBm")
                                         "n/a"))))
        (w/c64-form-row "IP address"
                        (w/c64-label (or (:ip ip)
                                         (some-> (:state ip) name)
                                         "n/a")))]))))

(defn- usbnet-rows
  "USB NETWORK block: switch, hostname, IP mode and static addresses."
  [{:keys [hover-popup net form errors off?]}]
  (let [mode    (:usbnet-ip-mode form)
        static? (= net/mode-static mode)
        fixed?  (or off? (not static?))]
    (-> [(w/c64-separator)
         (w/c64-header "USB NETWORK")
         (w/c64-desc usbnet-desc)]
        (into (map #(w/c64-label % {:style-class ["c64-warning-text" "c64-text-wrap"]}))
              usbnet-warnings)
        (into
         [(w/c64-form-row
           "USB network enabled"
           (w/c64-hover hover-popup [:net :usbnet] usbnet-toggle-hover
                        (w/c64-toggle (boolean (:usbnet net))
                                      {:event/type :net-usbnet-toggle}
                                      :disabled (or off? (nil? net)))))
          (text-row "Hostname" :hostname (:hostname form) off? errors
                    {:pref-column-count 18})
          (w/c64-form-row
           "IP mode"
           (w/c64-hover hover-popup [:net :usbnet-ip-mode] ip-mode-hover
                        (w/c64-combo net/ip-modes mode {:event/type :net-ip-mode}
                                     :disabled (or off? (nil? form)))))
          (w/c64-desc (get ip-mode-descs mode ""))
          (text-row "Static IP address" :static-ip (:static-ip form) fixed? errors
                    {:pref-column-count 16})
          (text-row "Netmask" :netmask (:netmask form) fixed? errors
                    {:pref-column-count 16})
          (text-row "Gateway (optional)" :gateway (:gateway form) fixed? errors
                    {:pref-column-count 16})]))))

(defn network-section
  "Network controls from a connection, staged :net-ui map and
   board map (state :net)."
  [{:keys [connection net-ui net hover-popup]}]
  (let [reason (net-reason connection)
        busy?  (boolean (:busy net-ui))
        off?   (or (some? reason) busy?)
        form   (:form net-ui)
        errors (:errors net-ui)
        wifi?  (model/supports? connection :wifi)
        nsd?   (model/supports? connection :nsd)
        bt?    (model/supports? connection :bt-nsd)
        usb?   (model/supports? connection :usbnet)]
    {:fx/type     :v-box
     :style-class "c64-vbox"
     :spacing     8
     :padding     {:top 8 :right 8 :bottom 8 :left 8}
     :children
     (cond->
      [(w/c64-header "NETWORK")
       (w/c64-desc (if usb? usbnet-intro-text intro-text))]
       reason
       (conj (w/c64-label (reason-text reason) {:style-class ["c64-warning-text" "c64-text-wrap"]}))
       (not reason)
       (into
        (cond->
         (into
          [(w/c64-separator)
           (w/c64-header (if usb? "USB NETWORK AND NSD SETTINGS" "WIFI AND NSD SETTINGS"))
           (w/c64-desc (if usb? usbnet-actions-desc actions-desc))
           {:fx/type     :h-box
            :style-class "c64-hbox"
            :spacing     6
            :children
            [(w/c64-hover-button hover-popup [:net :read]
                                 (if usb? usbnet-read-hover read-hover)
                                 "READ" {:event/type :net-read}
                                 {:disabled off?})
             (w/c64-hover-button hover-popup [:net :apply]
                                 (if usb? usbnet-apply-hover apply-hover)
                                 "APPLY" {:event/type :net-apply}
                                 {:disabled (or off? (nil? form))})
             (w/c64-hover-button hover-popup [:net :forget]
                                 (if usb? usbnet-forget-hover forget-hover)
                                 "FORGET" {:event/type :net-forget}
                                 {:disabled off?
                                  :style-class "c64-button-danger"})]}
           (w/c64-label (or (:msg net-ui) "") {:style-class ["c64-label-dim" "c64-text-wrap"]})
           (w/c64-separator)
           (w/c64-header "STATUS")]
          (status-rows net (not usb?)))
          usb?
          (into (usbnet-rows {:hover-popup hover-popup :net net :form form
                              :errors errors :off? off?}))
          wifi?
          (into
           [(w/c64-separator)
            (w/c64-header "WIFI")
            (w/c64-desc wifi-desc)
            (toggle-row hover-popup "WiFi enabled" :wifi (:wifi form) off?
                        wifi-toggle-hover)
            (w/c64-desc wifi-note)
            (text-row "SSID (network name)" :ssid (:ssid form) off? errors
                      {:pref-column-count 24})
            (psk-row off? errors)
            (w/c64-desc psk-note)
            (text-row "Hostname" :hostname (:hostname form) off? errors
                      {:pref-column-count 18})])
          nsd?
          (into
           [(w/c64-separator)
            (w/c64-header "NSD")
            (w/c64-desc (if usb? usbnet-nsd-desc nsd-desc))
            (toggle-row hover-popup "NSD enabled" :nsd (:nsd form) off?
                        nsd-toggle-hover)
            (text-row "NSD port" :port-text (:port-text form) off? errors
                      {:pref-column-count 6 :max-width 90})
            (toggle-row hover-popup "Discovery enabled" :discovery
                        (:discovery form) off? discovery-toggle-hover)])
          bt?
          (into
           [(w/c64-separator)
            (w/c64-header "BLUETOOTH")
            (w/c64-desc bt-desc)
            (w/c64-form-row
             "NSD over Bluetooth"
             (w/c64-hover hover-popup [:net :bt-nsd] bt-toggle-hover
                          (w/c64-toggle (boolean (:bt-nsd net))
                                        {:event/type :net-bt-toggle}
                                        :disabled (or off? (nil? net)))))]))))}))
