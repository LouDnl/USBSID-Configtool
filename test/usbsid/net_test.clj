(ns usbsid.net-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [usbsid.net :as net]))

(defn- buf
  "64 byte array: valid header and trailer, then [index value] pairs."
  [& pairs]
  (let [b (byte-array 64)]
    (aset b 0 (unchecked-byte 0x7A))
    (aset b 1 (unchecked-byte 0x7F))
    (aset b 62 (unchecked-byte 0x8F))
    (aset b 63 (unchecked-byte 0xFF))
    (doseq [[i v] (partition 2 pairs)]
      (aset b (int i) (unchecked-byte (int v))))
    b))

(defn- put-str [^bytes b from s]
  (doseq [[i c] (map-indexed vector (.getBytes ^String s "UTF-8"))]
    (aset b (int (+ from i)) c))
  b)

(defn- fixture []
  (doto (buf 59 0x34 60 0x12 61 0x0B)
    (put-str 2 "HomeNet")
    (put-str 35 "usbsid-test")))

(deftest parse-netcfg-fixture
  (is (= {:ssid "HomeNet" :hostname "usbsid-test" :port 0x1234
          :wifi true :nsd true :bt-nsd false :discovery true
          :usbnet-ip-mode 0 :usbnet false}
         (net/parse-netcfg (fixture)))))

(deftest parse-netcfg-port-little-endian
  (is (= 0x0102 (:port (net/parse-netcfg (buf 59 0x02 60 0x01)))))
  (is (= 6581 (:port (net/parse-netcfg (buf 59 (bit-and 6581 0xff) 60 (bit-shift-right 6581 8)))))))

(deftest port-frame-big-endian
  (is (= [0x76 0x01 0x02] (net/port-frame 0x0102)))
  (is (= [0x76 0x19 0xB5] (net/port-frame 6581)))
  (is (thrown? clojure.lang.ExceptionInfo (net/port-frame 0)))
  (is (thrown? clojure.lang.ExceptionInfo (net/port-frame 65536))))

(deftest flag-bits
  (doseq [[v k] [[0x01 :wifi] [0x02 :nsd] [0x04 :bt-nsd] [0x08 :discovery]]]
    (let [m (net/parse-netcfg (buf 61 v))]
      (is (true? (get m k)) (str k))
      (is (= 1 (count (filter true? (map m [:wifi :nsd :bt-nsd :discovery]))))))
    (is (= 0 (:usbnet-ip-mode (net/parse-netcfg (buf 61 v))))))
  (is (= 2 (:usbnet-ip-mode (net/parse-netcfg (buf 61 0x20)))))
  (is (= 3 (:usbnet-ip-mode (net/parse-netcfg (buf 61 0x30))))))

(deftest parse-netcfg-validation
  (is (nil? (net/parse-netcfg nil)))
  (is (nil? (net/parse-netcfg (byte-array 63))))
  (is (nil? (net/parse-netcfg (buf 0 0x30))))
  (is (nil? (net/parse-netcfg (buf 1 0x00))))
  (is (nil? (net/parse-netcfg (buf 62 0x00))))
  (is (nil? (net/parse-netcfg (buf 63 0x00)))))

(deftest parse-netcfg-full-length-strings
  (let [ssid (apply str (repeat 32 \s))
        host (apply str (repeat 23 \h))
        m    (net/parse-netcfg (doto (buf) (put-str 2 ssid) (put-str 35 host)))]
    (is (= ssid (:ssid m)))
    (is (= host (:hostname m)))))

(deftest string-limits
  (is (= 34 (count (net/ssid-frame (apply str (repeat 32 \a))))))
  (is (thrown? clojure.lang.ExceptionInfo (net/ssid-frame (apply str (repeat 33 \a)))))
  (is (= 63 (count (net/psk-frame (apply str (repeat 61 \a))))))
  (is (thrown? clojure.lang.ExceptionInfo (net/psk-frame (apply str (repeat 62 \a)))))
  (is (= 25 (count (net/hostname-frame (apply str (repeat 23 \a))))))
  (is (thrown? clojure.lang.ExceptionInfo (net/hostname-frame (apply str (repeat 24 \a)))))
  (testing "limit counts UTF-8 bytes"
    (is (thrown? clojure.lang.ExceptionInfo (net/ssid-frame (apply str (repeat 17 "é"))))))
  (testing "layout and NUL refusal"
    (is (= [0x71 3 0x61 0x62 0x63] (net/ssid-frame "abc")))
    (is (= [0x71 0] (net/ssid-frame "")))
    (is (= [0x72 1 0x78] (net/psk-frame "x")))
    (is (= [0x73 2 0x68 0x69] (net/hostname-frame "hi")))
    (is (thrown? clojure.lang.ExceptionInfo (net/ssid-frame "a\u0000b")))))

(deftest error-message-hides-value
  (let [secret (apply str (repeat 70 \q))
        e      (try (net/psk-frame secret) (catch clojure.lang.ExceptionInfo e e))]
    (is (not (.contains (str (.getMessage e) (pr-str (ex-data e))) "qqq")))))

(deftest flag-frames
  (is (= [0x74 1] (net/wifi-enable-frame true)))
  (is (= [0x75 0] (net/nsd-enable-frame false)))
  (is (= [0x79 1] (net/bt-nsd-frame true)))
  (is (= [0x7C 1] (net/discovery-frame true)))
  (is (= 0x77 (first net/apply-frame)))
  (is (= 0x78 (first net/forget-frame))))

(deftest ipv4
  (is (= [192 168 1 50] (net/parse-ipv4 "192.168.1.50")))
  (is (= [0 0 0 1] (net/parse-ipv4 "0.0.0.1")))
  (is (nil? (net/parse-ipv4 "0.0.0.0")))
  (is (nil? (net/parse-ipv4 "255.255.255.255")))
  (is (nil? (net/parse-ipv4 "256.1.1.1")))
  (is (nil? (net/parse-ipv4 "1.2.3")))
  (is (nil? (net/parse-ipv4 "1.2.3.4.5")))
  (is (nil? (net/parse-ipv4 "1.2.3.x")))
  (is (nil? (net/parse-ipv4 "")))
  (is (nil? (net/parse-ipv4 nil)))
  (is (true? (net/valid-ipv4? "10.0.0.1")))
  (is (false? (net/valid-ipv4? "0.0.0.0"))))

(def ^:private board
  {:ssid "HomeNet" :hostname "usbsid" :port 6581
   :wifi true :nsd true :bt-nsd false :discovery true})

(deftest plan-unchanged-is-empty
  (is (= [] (net/apply-plan board {})))
  (is (= [] (net/apply-plan board board)))
  (is (= [] (net/apply-plan board (assoc board :psk ""))))
  (is (= [] (net/apply-plan board (assoc board :psk nil)))))

(deftest plan-psk-only-when-set
  (is (= [[0x72 3 0x61 0x62 0x63] net/apply-frame]
         (net/apply-plan board (assoc board :psk "abc"))))
  (is (not-any? #(= 0x72 (first %))
                (net/apply-plan board (assoc board :ssid "Other" :psk "")))))

(deftest plan-changed-fields-only
  (is (= [[0x76 0x19 0xB6] net/apply-frame]
         (net/apply-plan board (assoc board :port 6582))))
  (is (= [[0x75 0] net/apply-frame]
         (net/apply-plan board {:nsd false :ssid "HomeNet"}))))

(deftest plan-order-apply-last
  (let [form {:ssid "New" :psk "pw" :hostname "h" :wifi false :nsd false
              :discovery false :port 1234 :bt-nsd true}
        plan (net/apply-plan board form)]
    (is (= [0x71 0x72 0x73 0x74 0x75 0x7C 0x76 0x79 0x77] (mapv first plan)))
    (is (= net/apply-frame (last plan)))
    (is (= 1 (count (filter #(= 0x77 (first %)) plan))))))

(deftest plan-invalid-field-throws
  (is (thrown? clojure.lang.ExceptionInfo
               (net/apply-plan board (assoc board :ssid (apply str (repeat 40 \a)))))))

(deftest form-errors-test
  (is (= {} (net/form-errors board)))
  (is (= #{:ssid :psk :hostname :port}
         (set (keys (net/form-errors {:ssid (apply str (repeat 33 \a))
                                      :psk (apply str (repeat 62 \a))
                                      :hostname (apply str (repeat 24 \a))
                                      :port 0}))))))

(deftest status-parser
  (is (= {:built? true :link-up true :session-active false :rssi -39}
         (net/parse-status (byte-array (map unchecked-byte [1 0 1 0xD9])))))
  (is (= {:built? true :link-up false :session-active true :rssi nil}
         (net/parse-status (byte-array (map unchecked-byte [0 1 0 0xD9])))))
  (is (= 10 (:rssi (net/parse-status (byte-array [1 1 1 10])))))
  (testing "no network build"
    (is (= {:built? false :link-up nil :session-active nil :rssi nil}
           (net/parse-status (byte-array (map unchecked-byte [0xFF 0xFF 0xFF 0x00]))))))
  (is (nil? (net/parse-status (byte-array 3))))
  (is (nil? (net/parse-status nil))))

(deftest ip-parser
  (is (= {:code 3 :state :connected :ip "192.168.0.104"}
         (net/parse-ip (byte-array (map unchecked-byte [3 192 168 0 104])))))
  (is (= {:code 1 :state :down :ip nil}
         (net/parse-ip (byte-array (map unchecked-byte [1 9 9 9 9])))))
  (is (= :no-net-build (:state (net/parse-ip (byte-array (map unchecked-byte [0xFF 0 0 0 0]))))))
  (is (nil? (net/parse-ip (byte-array 4)))))

(deftest labels-hide-values
  (is (= "PSK sent" (net/frame-label (net/psk-frame "secret"))))
  (is (= "SSID sent" (net/frame-label (net/ssid-frame "x")))))

(deftest usbnet-switch-bit
  (is (true? (:usbnet (net/parse-netcfg (buf 61 0x40)))))
  (is (false? (:usbnet (net/parse-netcfg (buf 61 0x3F))))))

(deftest usbnet-ipcfg-parser
  (is (= {:usbnet-ip-mode 1 :static-ip "192.168.7.2" :netmask "255.255.255.0"
          :gateway ""}
         (net/parse-ipcfg (byte-array (map unchecked-byte
                                           [1 192 168 7 2 255 255 255 0 0 0 0 0])))))
  (is (nil? (net/parse-ipcfg (byte-array 12))))
  (is (nil? (net/parse-ipcfg nil))))

(deftest usbnet-frames
  (is (= [0x8B 1] (net/set-usbnet-frame true)))
  (is (= [0x8B 0] (net/set-usbnet-frame false)))
  (is (= [0x7D 2] (net/ip-mode-frame net/mode-dhcp-server)))
  (is (thrown? clojure.lang.ExceptionInfo (net/ip-mode-frame 3)))
  (is (= [0x7E 192 168 7 2 255 255 255 0 192 168 7 1]
         (net/static-frame "192.168.7.2" "255.255.255.0" "192.168.7.1")))
  (is (= [0x7E 10 0 0 2 255 0 0 0 0 0 0 0]
         (net/static-frame "10.0.0.2" "255.0.0.0" "")
         (net/static-frame "10.0.0.2" "255.0.0.0" "0.0.0.0")))
  (is (thrown? clojure.lang.ExceptionInfo (net/static-frame "" "255.0.0.0" "")))
  (is (thrown? clojure.lang.ExceptionInfo (net/static-frame "10.0.0.2" "255.0.255.0" "")))
  (is (thrown? clojure.lang.ExceptionInfo (net/static-frame "10.0.0.2" "255.0.0.0" "x"))))

(def ^:private usb-board
  {:hostname "usbsid" :port 6581 :nsd true :discovery true :usbnet true
   :usbnet-build true :usbnet-ip-mode 2 :static-ip "" :netmask "" :gateway ""})

(def ^:private static-form
  {:usbnet-ip-mode 1 :static-ip "192.168.7.2" :netmask "255.255.255.0" :gateway ""})

(deftest plan-usbnet-address
  (is (= [] (net/apply-plan usb-board usb-board)))
  (testing "switching to static sends mode and address, apply last"
    (is (= [[0x7D 1] [0x7E 192 168 7 2 255 255 255 0 0 0 0 0] net/apply-frame]
           (net/apply-plan usb-board (merge usb-board static-form)))))
  (testing "stored address is not sent again"
    (let [stored (merge usb-board static-form {:usbnet-ip-mode 2})]
      (is (= [[0x7D 1] net/apply-frame]
             (net/apply-plan stored (assoc stored :usbnet-ip-mode 1 :gateway "0.0.0.0"))))))
  (testing "addresses outside static mode are not sent"
    (is (= [] (net/apply-plan usb-board (assoc usb-board :static-ip "junk")))))
  (testing "one changed address sends a whole frame"
    (let [board (merge usb-board static-form)]
      (is (= [[0x7E 192 168 7 2 255 255 255 0 192 168 7 1] net/apply-frame]
             (net/apply-plan board (assoc board :gateway "192.168.7.1")))))))

(deftest usbnet-form-errors
  (is (= {} (net/form-errors (merge usb-board static-form))))
  (is (= {} (net/form-errors (assoc usb-board :static-ip "junk"))))
  (is (= #{:static-ip :netmask}
         (set (keys (net/form-errors (assoc usb-board :usbnet-ip-mode 1))))))
  (is (= #{:gateway}
         (set (keys (net/form-errors (merge usb-board static-form {:gateway "1.2"})))))))

(deftest usbnet-labels
  (is (= ["USB network IP mode sent" "USB network static address sent"
          "USB network switch sent"]
         (mapv net/frame-label [[0x7D 1] [0x7E] [0x8B 1]]))))
