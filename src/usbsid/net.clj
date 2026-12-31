;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; net.clj (Configtool)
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


(ns usbsid.net
  "Network config codec: parse READ_NETCFG, WIFI_STATUS and WIFI_READ_IP
   replies, build the network write frames and plan a form apply. Pure,
   no driver access. A frame is a vector of ints, command byte first."
  (:require
   [clojure.string :as string]))

;;; Command bytes

(def cmd-wifi-status    0x70)
(def cmd-set-ssid       0x71)
(def cmd-set-psk        0x72)
(def cmd-set-hostname   0x73)
(def cmd-wifi-enable    0x74)
(def cmd-nsd-enable     0x75)
(def cmd-nsd-port       0x76)
(def cmd-apply          0x77)
(def cmd-forget         0x78)
(def cmd-bt-nsd-enable  0x79)
(def cmd-read-netcfg    0x7A)
(def cmd-wifi-read-ip   0x7B)
(def cmd-discovery      0x7C)
(def cmd-usbnet-ip-mode 0x7D)
(def cmd-usbnet-static  0x7E)
(def cmd-usbnet-ipcfg   0x7F)
(def cmd-set-usbnet     0x8B)

;;; USB network IP modes

(def mode-dhcp-client 0)
(def mode-static      1)
(def mode-dhcp-server 2)

(def ip-modes
  "USB network IP mode choices in display order."
  [{:key mode-dhcp-server :label "DHCP server (default)"}
   {:key mode-static      :label "Static"}
   {:key mode-dhcp-client :label "DHCP client"}])

;;; Limits in bytes on the wire

(def ssid-max     32)
(def psk-max      61)
(def hostname-max 23)

;;; Reply parsers

(defn- u8
  "Unsigned byte at index i."
  [^bytes b i]
  (bit-and (long (aget b (int i))) 0xff))

(defn- s8
  "Signed byte at index i."
  [^bytes b i]
  (long (aget b (int i))))

(defn valid-netcfg?
  "True for a 64 byte READ_NETCFG reply: initiator 0x7A, verification 0x7F,
   end byte 0x8F at 62, terminator 0xFF at 63."
  [^bytes b]
  (boolean
   (and b
        (= (alength b) 64)
        (= (u8 b 0) cmd-read-netcfg)
        (= (u8 b 1) 0x7F)
        (= (u8 b 62) 0x8F)
        (= (u8 b 63) 0xFF))))

(defn- cstring
  "Decode the NUL terminated string in b[from, from + n)."
  [^bytes b from n]
  (let [end (loop [i from]
              (if (and (< i (+ from n)) (not (zero? (aget b (int i)))))
                (recur (inc i))
                i))]
    (String. b (int from) (int (- end from)) "UTF-8")))

(defn parse-netcfg
  "Parse a READ_NETCFG reply into a map, or nil when the reply is invalid.
   Keys: :ssid :hostname :port :wifi :nsd :bt-nsd :discovery :usbnet-ip-mode
   :usbnet.
   Port is little-endian on the read side. The PSK is never returned."
  [^bytes b]
  (when (valid-netcfg? b)
    (let [flags (u8 b 61)]
      {:ssid            (cstring b 2 32)
       :hostname        (cstring b 35 23)
       :port            (bit-or (u8 b 59) (bit-shift-left (u8 b 60) 8))
       :wifi            (pos? (bit-and flags 0x01))
       :nsd             (pos? (bit-and flags 0x02))
       :bt-nsd          (pos? (bit-and flags 0x04))
       :discovery       (pos? (bit-and flags 0x08))
       :usbnet-ip-mode  (bit-and (bit-shift-right flags 4) 0x03)
       :usbnet          (pos? (bit-and flags 0x40))})))

(defn parse-status
  "Parse a WIFI_STATUS reply {link_up, session_active, rssi_valid, rssi}.
   Return nil on a short reply. Keys: :built? (false when byte 0 is 0xFF),
   :link-up, :session-active (nil when NSD is not built), :rssi (signed dBm,
   nil unless rssi_valid is 1)."
  [^bytes b]
  (when (and b (>= (alength b) 4))
    (let [link  (u8 b 0)
          sess  (u8 b 1)
          valid (u8 b 2)]
      {:built?         (not= link 0xFF)
       :link-up        (when (not= link 0xFF) (pos? link))
       :session-active (when (not= sess 0xFF) (pos? sess))
       :rssi           (when (= valid 1) (s8 b 3))})))

(def ip-states
  "WIFI_READ_IP state codes."
  {0 :off 1 :down 2 :connecting 3 :connected 0xFF :no-net-build})

(defn parse-ip
  "Parse a WIFI_READ_IP reply {state, ip0..ip3}. Return nil on a short reply.
   :ip is a dotted string when connected, else nil."
  [^bytes b]
  (when (and b (>= (alength b) 5))
    (let [code (u8 b 0)]
      {:code  code
       :state (get ip-states code :invalid)
       :ip    (when (= code 3)
                (string/join "." (map #(u8 b %) (range 1 5))))})))

(defn- dotted
  "Dotted string of 4 bytes from index `from`, empty string for 0.0.0.0."
  [^bytes b from]
  (let [octets (map #(u8 b %) (range from (+ from 4)))]
    (if (every? zero? octets) "" (string/join "." octets))))

(defn parse-ipcfg
  "Parse a USBNET_READ_IPCFG reply {mode, ip, netmask, gateway}. Return nil on
   a short reply. Unset addresses are empty strings."
  [^bytes b]
  (when (and b (>= (alength b) 13))
    {:usbnet-ip-mode (u8 b 0)
     :static-ip      (dotted b 1)
     :netmask        (dotted b 5)
     :gateway        (dotted b 9)}))

;;; IPv4

(defn parse-ipv4
  "Parse a dotted quad into a vector of 4 ints, nil when malformed or when
   the address is 0.0.0.0 or 255.255.255.255."
  [s]
  (when (and (string? s) (re-matches #"\d{1,3}(\.\d{1,3}){3}" s))
    (let [octets (mapv #(Long/parseLong %) (string/split s #"\."))]
      (when (and (every? #(<= 0 % 255) octets)
                 (not (apply = 0 octets))
                 (not (apply = 255 octets)))
        octets))))

(defn valid-ipv4?
  "True when s is a usable dotted quad."
  [s]
  (some? (parse-ipv4 s)))

;;; Frame builders

(defn- utf8-bytes
  "UTF-8 bytes of s as a vector of unsigned ints."
  [s]
  (mapv #(bit-and (long %) 0xff) (.getBytes ^String s "UTF-8")))

(defn- string-frame
  "Frame [cmd len bytes...]. Throw ex-info on a too long value or a NUL
   byte. A message never holds the value."
  [cmd field limit s]
  (let [bs (utf8-bytes (or s ""))]
    (when (> (count bs) limit)
      (throw (ex-info (str field " too long, limit " limit " bytes")
                      {:field field :limit limit})))
    (when (some zero? bs)
      (throw (ex-info (str field " holds a NUL byte") {:field field})))
    (into [cmd (count bs)] bs)))

(defn ssid-frame     [s] (string-frame cmd-set-ssid     :ssid     ssid-max     s))
(defn psk-frame      [s] (string-frame cmd-set-psk      :psk      psk-max      s))
(defn hostname-frame [s] (string-frame cmd-set-hostname :hostname hostname-max s))

(defn- flag-frame [cmd on] [cmd (if on 1 0)])

(defn wifi-enable-frame [on] (flag-frame cmd-wifi-enable on))
(defn nsd-enable-frame  [on] (flag-frame cmd-nsd-enable on))
(defn bt-nsd-frame      [on] (flag-frame cmd-bt-nsd-enable on))
(defn discovery-frame   [on] (flag-frame cmd-discovery on))

(defn port-frame
  "Frame [0x76 high low], big-endian on the write side. Throw ex-info
   unless the port is 1-65535."
  [port]
  (when-not (and (integer? port) (<= 1 port 0xFFFF))
    (throw (ex-info "port out of range 1-65535" {:field :port})))
  [cmd-nsd-port (bit-and (bit-shift-right port 8) 0xff) (bit-and port 0xff)])

(defn set-usbnet-frame [on] (flag-frame cmd-set-usbnet on))

(defn ip-mode-frame
  "Frame [0x7D mode]. Throw ex-info on an unknown mode."
  [mode]
  (when-not (#{mode-dhcp-client mode-static mode-dhcp-server} mode)
    (throw (ex-info "unknown IP mode" {:field :usbnet-ip-mode})))
  [cmd-usbnet-ip-mode mode])

(defn- host-octets
  "Octets of a static IP address. Throw ex-info when unusable."
  [s]
  (or (parse-ipv4 (string/trim (str s)))
      (throw (ex-info "enter an IPv4 address" {:field :static-ip}))))

(defn- netmask-octets
  "Octets of a netmask. Throw ex-info unless its one bits are contiguous."
  [s]
  (let [octets   (parse-ipv4 (string/trim (str s)))
        inverted (when octets
                   (bit-and (bit-not (reduce #(+ (* 256 %1) %2) 0 octets))
                            0xFFFFFFFF))]
    (if (and inverted (zero? (bit-and inverted (inc inverted))))
      octets
      (throw (ex-info "enter a netmask such as 255.255.255.0" {:field :netmask})))))

(defn- gateway-octets
  "Octets of a gateway, zeros for a blank one. Throw ex-info when malformed."
  [s]
  (let [text (string/trim (str s))]
    (cond
      (contains? #{"" "0.0.0.0"} text) [0 0 0 0]
      :else (or (parse-ipv4 text)
                (throw (ex-info "enter an IPv4 address or leave empty"
                                {:field :gateway}))))))

(defn static-frame
  "Frame [0x7E ip netmask gateway] of dotted strings, 12 address bytes. A
   blank gateway means none. Throw ex-info on an invalid address."
  [ip netmask gateway]
  (vec (concat [cmd-usbnet-static]
               (host-octets ip)
               (netmask-octets netmask)
               (gateway-octets gateway))))

(def apply-frame  [cmd-apply 0])
(def forget-frame [cmd-forget 0])

;;; Form validation and apply plan

(defn form-errors
  "Map of field to message for every invalid field present in form. Empty
   map when valid. Never includes a field value."
  [form]
  (let [chk (fn [k f] (try (f) nil
                           (catch clojure.lang.ExceptionInfo e [k (.getMessage e)])))]
    (into {}
          (remove nil?
                  [(when (some? (:ssid form)) (chk :ssid #(ssid-frame (:ssid form))))
                   (when (not (string/blank? (:psk form))) (chk :psk #(psk-frame (:psk form))))
                   (when (some? (:hostname form)) (chk :hostname #(hostname-frame (:hostname form))))
                   (when (some? (:port form)) (chk :port #(port-frame (:port form))))
                   ; static addresses count in static mode only
                   (when (= mode-static (:usbnet-ip-mode form))
                     (chk :static-ip #(host-octets (:static-ip form))))
                   (when (= mode-static (:usbnet-ip-mode form))
                     (chk :netmask #(netmask-octets (:netmask form))))
                   (when (= mode-static (:usbnet-ip-mode form))
                     (chk :gateway #(gateway-octets (:gateway form))))]))))

(defn- changed?
  "True when form has a non-nil value for k that differs from board."
  [form board k]
  (and (some? (get form k))
       (not= (get form k) (get board k))))

(defn- static-changed?
  "True when form holds static mode and an address frame differing from board."
  [form board]
  (let [frame (fn [m] (try (static-frame (:static-ip m) (:netmask m) (:gateway m))
                           (catch clojure.lang.ExceptionInfo _ nil)))]
    (and (= mode-static (:usbnet-ip-mode form))
         (not= (frame form) (frame board)))))

(defn- static-frame-of
  [{:keys [static-ip netmask gateway]}]
  (static-frame static-ip netmask gateway))

(defn apply-plan
  "Ordered frames that bring board to form. Changed fields only, a PSK
   frame only for a non-empty :psk, WIFI_APPLY last, empty when nothing
   changed. A nil form value means untouched. Throw ex-info on an invalid
   field."
  [board form]
  (let [frames (cond-> []
                 (changed? form board :ssid)      (conj (ssid-frame (:ssid form)))
                 (not (string/blank? (:psk form))) (conj (psk-frame (:psk form)))
                 (changed? form board :hostname)  (conj (hostname-frame (:hostname form)))
                 (changed? form board :wifi)      (conj (wifi-enable-frame (:wifi form)))
                 (changed? form board :nsd)       (conj (nsd-enable-frame (:nsd form)))
                 (changed? form board :discovery) (conj (discovery-frame (:discovery form)))
                 (changed? form board :port)      (conj (port-frame (:port form)))
                 (changed? form board :usbnet-ip-mode)
                 (conj (ip-mode-frame (:usbnet-ip-mode form)))
                 (static-changed? form board)     (conj (static-frame-of form))
                 (changed? form board :bt-nsd)    (conj (bt-nsd-frame (:bt-nsd form))))]
    (if (empty? frames) [] (conj frames apply-frame))))

(defn frame-label
  "Log label for a frame. Never holds a value."
  [frame]
  (case (long (first frame))
    0x71 "SSID sent"
    0x72 "PSK sent"
    0x73 "Hostname sent"
    0x74 "WiFi enable sent"
    0x75 "NSD enable sent"
    0x76 "NSD port sent"
    0x77 "Network apply sent"
    0x78 "Network forget sent"
    0x79 "Bluetooth NSD sent"
    0x7C "Discovery sent"
    0x7D "USB network IP mode sent"
    0x7E "USB network static address sent"
    0x8B "USB network switch sent"
    "Network command sent"))
