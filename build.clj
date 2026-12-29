;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; build.clj (Configtool build)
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

(ns build
  (:refer-clojure :exclude [test])
  (:require
   [clojure.edn :as edn]
   [clojure.tools.build.api :as b]
   [clojure.string :as string])
  (:import
   [java.io File]))

(def lib        'org.clojars.loud/usbsid-configtool)
(def main       'usbsid.core)
(def app-name   "USBSID-Configtool")
(def class-dir  "target/classes")

;;; version stamping
;
; resources/.version contains the version (e.g. 0.5.0). Local builds and CI
; tagged builds (d* tags) get a date appended (0.5.0-20261216) so builds can be
; told apart. Versioned releases (v* tags) and plain branch CI builds stay as is.
;
; - Local: build tasks stamp the file for the duration of the task and put
;   the original content back afterwards (also on failure or Ctrl-C).
; - CI (env CI set): tasks never touch the file. The workflow runs
;   `clojure -T:build stamp` on d* tags only, which stamps the checkout for all
;   later steps (the runner checkout is thrown away).

(def ^:private version-file "resources/.version")
(def ^:private stamp-re #"-\d{8}$")

(defn- version
  "Current content of resources/.version, whitespace trimmed."
  []
  (string/trim (slurp version-file)))

(defn- base-version
  "Version without the -YYYYMMDD build stamp."
  [v]
  (string/replace v stamp-re ""))

(defn- stamp-date
  "Date of a CI d<YYYYMMDD> tag, else today, as YYYYMMDD."
  []
  (or (some->> (System/getenv "GITHUB_REF_NAME") (re-matches #"d(\d{8})\b.*") second)
      (.format (java.time.LocalDate/now)
               (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd"))))

(defn- uber-file []
  (format "target/%s-%s.jar" (name lib) (version)))

(defn stamp
  "Stamp resources/.version with the build date (0.5.0 -> 0.5.0-20261216) and
  leave it stamped. Used by CI on d* tags. Re-stamping replaces an old stamp."
  [opts]
  (let [orig    (slurp version-file)
        stamped (str (base-version (string/trim orig)) "-" (stamp-date)
                     (re-find #"\s*$" orig))]
    (spit version-file stamped)
    (println (str "Stamped " version-file ": " (string/trim stamped))))
  opts)

(defn- with-version-stamp
  "Run f with resources/.version stamped, restore the original content after.
  In CI (env CI set) f runs as is, see `stamp`."
  [f]
  (if (System/getenv "CI")
    (f)
    (let [orig (slurp version-file)
          hook (Thread. ^Runnable #(spit version-file orig))]
      (.addShutdownHook (Runtime/getRuntime) hook)
      (try
        (spit version-file (str (base-version (string/trim orig)) "-" (stamp-date)
                                (re-find #"\s*$" orig)))
        (println (str "Version stamped for this build: " (version)))
        (f)
        (finally
          (spit version-file orig)
          (.removeShutdownHook (Runtime/getRuntime) hook)
          (println (str "Restored " version-file ": " (string/trim orig))))))))

(def ^:private driver-group    "usbsid")
(def ^:private driver-artifact "usbsid-usb-driver-library-java")
(defn- driver-version
  "Return the driver version `deps.edn` asks for, the only place it is set."
  []
  (let [v (get-in (edn/read-string (slurp "deps.edn"))
                  [:deps (symbol driver-group driver-artifact) :mvn/version])]
    (or v (throw (ex-info (str "No " driver-group "/" driver-artifact " in deps.edn") {})))))

(defn- ensure-driver!
  "Install USBSID driver JAR/POM into the local Maven repo from assets/driver/ if absent."
  []
  (let [driver-version (driver-version)
        sep        File/separator
        m2-repo    (str (System/getProperty "user.home") sep ".m2" sep "repository")
        target-dir (File. (str m2-repo sep driver-group sep driver-artifact sep driver-version))
        jar-name   (str driver-artifact "-" driver-version ".jar")
        pom-name   (str driver-artifact "-" driver-version ".pom")
        target-jar (File. target-dir jar-name)]
    (when-not (.exists target-jar)
      (let [src-jar (File. (str "assets" sep "driver" sep jar-name))
            src-pom (File. (str "assets" sep "driver" sep pom-name))]
        (when-not (.exists src-jar)
          (throw (ex-info "Driver JAR not found in local Maven repo or assets/driver/"
                          {:looked-for (.getAbsolutePath src-jar)})))
        (println "\nDriver not in local Maven repo - installing from assets/driver/...")
        (.mkdirs target-dir)
        (b/copy-file {:src (.getPath src-jar) :target (.getPath (File. target-dir jar-name))})
        (when (.exists src-pom)
          (b/copy-file {:src (.getPath src-pom) :target (.getPath (File. target-dir pom-name))}))
        (println (str "  Installed " jar-name " -> " (.getAbsolutePath target-dir)))))))

; JVM args for JavaFX 11+ running from a fat jar (non-modular classpath mode)
(def jfx-opts
  ["--add-opens=javafx.graphics/com.sun.javafx.application=ALL-UNNAMED"
   "--add-opens=javafx.base/com.sun.javafx.runtime=ALL-UNNAMED"
   "--add-opens=javafx.controls/com.sun.javafx.scene.control=ALL-UNNAMED"])
(def java-opts
  ["--enable-native-access=ALL-UNNAMED"
   "--sun-misc-unsafe-memory-access=allow"]) ; JVM 22+
(def compile-opts
  (conj java-opts "-Dcljfx.skip-javafx-initialization=true"))
(def jfx-jvm-args
  (string/join " " (into jfx-opts java-opts)))
; jpackage launchers run JavaFX from the uberjar classpath, not as modules:
; jfx-opts only print "Unknown module" warnings there, leave them out
(def jpackage-opts
  java-opts)

; Platform / arch detection for selecting matching JavaFX classifier alias.
; macOS uberjar would otherwise pack BOTH $mac and $mac-aarch64 dylibs at
; identical JAR-root paths → uber merge drops one → arch mismatch at runtime.

(defn- mac-arm64-jdk
  "Returns `MAC_ARM64_JDK`, home of an arm64 JDK to package for Apple Silicon
  on an Intel Mac, or nil when unset or empty."
  []
  (not-empty (System/getenv "MAC_ARM64_JDK")))

(defn- host-jfx-alias
  "Returns deps.edn alias keyword for the target's mac classifier, or nil on non-mac.
  Target is the host, or arm64 with `MAC_ARM64_JDK` set."
  []
  (let [os   (string/lower-case (System/getProperty "os.name"))
        arch (string/lower-case (System/getProperty "os.arch"))]
    (when (string/includes? os "mac")
      (if (or (mac-arm64-jdk) (= arch "aarch64") (= arch "arm64"))
        :jfx-mac-arm
        :jfx-mac-x64))))

(defn- with-jfx-aliases
  "Appends host JavaFX alias (if any) to the supplied alias vec."
  [aliases]
  (if-let [a (host-jfx-alias)]
    (conj (vec aliases) a)
    (vec aliases)))


;;; unittests

(defn test
  "Run all tests via cognitect test-runner."
  [opts]
  (ensure-driver!)
  (let [basis    (b/create-basis {:aliases (with-jfx-aliases [:test])})
        cmds     (b/java-command
                  {:basis     basis
                   :main      'clojure.main
                   :main-args ["-m" "cognitect.test-runner"]})
        {:keys [exit]} (b/process cmds)]
    (when-not (zero? exit) (throw (ex-info "Tests failed" {}))))
  opts)


;;; uberjar

(defn- uber*
  [opts]
  (ensure-driver!)
  (b/delete {:path "target"})
  (let [basis (b/create-basis {:aliases (with-jfx-aliases [])})]
    (println "\nCopying sources and resources...")
    (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
    ; the driver jar has no version metadata, the app reads this at start
    (spit (str class-dir "/.driver-version") (driver-version))
    (println (str "\nCompiling " main "..."))
    (b/compile-clj {:basis      basis
                    :src-dirs   ["src"]
                    :class-dir  class-dir
                    :ns-compile [main]
                    :java-opts  compile-opts})
    (println "\nBuilding uberjar...")
    (let [skip (fn [_] nil)]  ; skip duplicate - return nil = no write
      (b/uber {:class-dir class-dir
               :uber-file (uber-file)
               :basis     basis
               :main      main
               :conflict-handlers
               {"^module-info.class$"    skip
                "^META-INF/MANIFEST.MF$" skip
                "^META-INF/maven/.*"     skip
                "^META-INF/services/.*"  :append
                "^META-INF/.*"           skip}}))
    (println (str "\nBuilt: " (uber-file) " ("
                  (int (/ (.length (File. ^String (uber-file))) 1024 1024))
                  " MB)")))
  opts)

(defn uber
  "Build a self-contained fat JAR including all deps + JavaFX platform JARs.
   On macOS hosts, picks exactly one mac classifier ($mac or $mac-aarch64) via
   `host-jfx-alias` to avoid the libprism_*.dylib collision.
   Local builds stamp the version with the date, see `with-version-stamp`."
  [opts]
  (with-version-stamp #(uber* opts))
  opts)


;;; launcher scripts

(defn- write-launchers []
  (let [jar   (str (name lib) "-" (version) ".jar")
        sh    (str "#!/bin/sh\n"
                   "DIR=\"$(cd \"$(dirname \"$0\")\" && pwd)\"\n"
                   "exec java " jfx-jvm-args " -jar \"$DIR/" jar "\" \"$@\"\n")
        bat   (str "@echo off\r\n"
                   "set DIR=%~dp0\r\n"
                   "java " (string/replace jfx-jvm-args "\n" " ") " -jar \"%DIR%" jar "\" %*\r\n")]
    (spit "target/run.sh"  sh)
    (spit "target/run.bat" bat)
    (.setExecutable (File. "target/run.sh") true)
    (println "  Wrote target/run.sh and target/run.bat")))


;;; jpackage

(defn- detect-pkg-type []
  (let [os (string/lower-case (System/getProperty "os.name"))]
    (cond
      (string/includes? os "linux")   "app-image"
      (string/includes? os "windows") "msi"
      (string/includes? os "mac")     "dmg"
      :else                           "app-image")))

; Linux jpackage runtime modules, replaces the full JDK module set (javac,
; jshell, jconsole, ...). jdeps on the uberjar reports java.base,
; java.desktop, java.net.http, java.sql, jdk.jfr, jdk.jsobject,
; jdk.unsupported and jdk.xml.dom; the rest covers reflective use
; (logging, prefs, naming, management, scripting, zipfs, accessibility).
(def ^:private linux-runtime-modules
  ["java.base" "java.desktop" "java.logging" "java.management" "java.naming"
   "java.net.http" "java.prefs" "java.scripting" "java.sql" "java.xml"
   "jdk.accessibility" "jdk.jfr" "jdk.jsobject" "jdk.net" "jdk.unsupported"
   "jdk.unsupported.desktop" "jdk.xml.dom" "jdk.zipfs"])

(defn- jpackage!
  "Invoke jpackage with the given arg vector. Throws on non-zero exit."
  [args]
  (let [{:keys [exit]} (b/process {:command-args args})]
    (when-not (zero? exit)
      (throw (ex-info "jpackage failed" {:exit exit :args args})))))

(defn- codesign-app!
  "Ad-hoc deep-sign the .app with hardened runtime + entitlements.

  jpackage's default ad-hoc signature only covers the launcher binary; the
  embedded JVM libraries and runtime-extracted JNI dylibs (libusb4java) stay
  unsigned. On Apple Silicon macOS 14+, entitlements (`device.usb`,
  `disable-library-validation`) bind only when a *whole* bundle carries a
  consistent signature, so an unsigned libusb4java.dylib leaves `libusb_open`
  blocked by TCC with no error - its connect call hangs forever.

  `--sign -` ad-hoc identity is enough to make the entitlements bind; proper
  Developer ID signing is still the long-term answer for distribution +
  notarization, but ad-hoc unblocks local + community Apple Silicon use today."
  [app-path entitlements]
  (println (str "Deep-signing " app-path " (ad-hoc, with entitlements)"))
  (let [{:keys [exit]}
        (b/process
         {:command-args ["codesign"
                         "--force"
                         "--deep"
                         "--options"       "runtime"
                         "--entitlements"  entitlements
                         "--sign"          "-"
                         app-path]})]
    (when-not (zero? exit)
      (throw (ex-info "codesign failed" {:exit exit :app app-path})))))

(defn- run-cmd!
  "Invoke a command with the given arg vector. Throws on non-zero exit."
  [args]
  (let [{:keys [exit]} (b/process {:command-args args})]
    (when-not (zero? exit)
      (throw (ex-info (str (first args) " failed") {:exit exit :args args})))))

(defn- swap-mac-launcher!
  "Replace the launcher of `app-path` with the one inside arm64 JDK `jdk`.
  jpackage copies the launcher of its own JDK, whatever the runtime image is."
  [app-path jdk]
  (let [dir      "target/jpackage-launcher"
        launcher (str dir "/jdk.jpackage/jdk/jpackage/internal/resources/jpackageapplauncher")
        exe      (str app-path "/Contents/MacOS/" app-name)]
    (run-cmd! ["jimage" "extract" "--include" "regex:.*/jpackageapplauncher"
               "--dir" dir (str jdk "/lib/modules")])
    (b/copy-file {:src launcher :target exe})
    (.setExecutable (File. ^String exe) true false)
    (run-cmd! ["lipo" exe "-verify_arch" "arm64"])
    (run-cmd! ["lipo" (str app-path "/Contents/runtime/Contents/Home/lib/server/libjvm.dylib")
               "-verify_arch" "arm64"])))

(defn- package*
  "Create a platform-native package using jpackage.
  On Linux: app-image (self-contained directory).
  On Windows: msi installer (requires WiX toolset), per-user install scope.
  On macOS: app-image → ad-hoc deep codesign → dmg (two-step so a
  resigned .app is what lands in the dmg).
  NOTE: cross-compilation not supported - run on each target platform.
  Exception: `MAC_ARM64_JDK` packages for Apple Silicon on an Intel Mac."
  [opts]
  (when-not (.exists (File. ^String (uber-file)))
    (uber* opts))
  (let [pkg-type  (or (:type opts) (detect-pkg-type))
        jar-name  (str (name lib) "-" (version) ".jar")
        input-dir "target/jpackage-input"
        dest      "target/package"
        ; macOS jpackage requires integers only, first component > 0.
        ; On macOS only: bump leading 0 to 1 (0.1.0 → 1.1.0) in package metadata.
        ; The -YYYYMMDD build stamp is not a valid package version, drop it.
        ver       (let [v     (string/replace (base-version (version)) "-SNAPSHOT" "")
                        macos (string/includes? (string/lower-case (System/getProperty "os.name")) "mac")
                        parts (string/split v #"\." 3)]
                    (if (and macos (= "0" (first parts)))
                      (string/join "." (cons "1" (rest parts)))
                      v))]
    ; Copy only the JAR into a clean input dir (avoids jpackage recursing into dest)
    (b/delete {:path input-dir})
    (b/delete {:path dest})
    (.mkdirs (File. input-dir))
    (.mkdirs (File. dest))
    (b/copy-file {:src (uber-file) :target (str input-dir "/" jar-name)})
    (let [os           (string/lower-case (System/getProperty "os.name"))
          win?         (string/includes? os "windows")
          mac?         (string/includes? os "mac")
          linux?       (string/includes? os "linux")
          icon         (cond
                         win?                          "resources/usbsid-configtool-icon.ico"
                         (string/includes? os "linux") "resources/usbsid-configtool-icon-flat.png"
                         mac?                          "resources/usbsid-configtool-icon.icns"
                         :else                         nil)
          ; macOS hardened-runtime (jpackage default) blocks System.load of unsigned
          ; libusb4java.dylib extracted from classifier JAR. Entitlements disable
          ; library validation so the JNI native loads. Without these the app hangs at
          ; UsbHostManager.getUsbServices() with a silent UnsatisfiedLinkError.
          entitlements "resources/mac-entitlements.plist"
          common-args  (cond-> (into
                                ["--name"           app-name
                                 "--app-version"    ver
                                 "--input"          input-dir
                                 "--main-jar"       jar-name
                                 "--main-class"     "usbsid.core"
                                 "--vendor"         "LouD"
                                 "--description"    "USBSID-Configuration Tool"
                                 "--copyright"      "Copyright 2024-2026 LouD, GPL-3.0-or-later"]
                                (mapcat #(vector "--java-options" %) jpackage-opts))
                         (and icon (.exists (File. ^String icon))) (into ["--icon" icon])
                         linux? (into ["--add-modules" (string/join "," linux-runtime-modules)])
                         (and mac? (.exists (File. ^String entitlements)))
                         (into ["--mac-entitlements" entitlements])
                         (and mac? (mac-arm64-jdk))
                         (into ["--runtime-image" (mac-arm64-jdk)])
                         win? (into ["--win-menu"
                                     "--win-menu-group"    "USBSID-Pico"
                                     "--win-shortcut"
                                     "--win-dir-chooser"
                                     "--win-per-user-install"
                                     "--win-upgrade-uuid"  "b2e8c4f1-3a5d-4e6b-9c7d-0f1e2a3b4c5d"]))]
      (if mac?
        ; Two-step macOS flow: app-image → deep codesign → dmg wrapping the resigned app.
        (let [app-dir  (str dest "/app-image")
              app-path (str app-dir "/" app-name ".app")]
          (.mkdirs (File. app-dir))
          (println (str "\nBuilding macOS app-image -> " app-dir "/..."))
          (jpackage! (into ["jpackage" "--type" "app-image" "--dest" app-dir] common-args))
          (when-let [jdk (mac-arm64-jdk)]
            (swap-mac-launcher! app-path jdk))
          (when (and (.exists (File. ^String entitlements))
                     (.exists (File. ^String app-path)))
            (codesign-app! app-path entitlements))
          (println (str "\nWrapping signed app into dmg -> " dest "/..."))
          (jpackage! ["jpackage"
                      "--type"          "dmg"
                      "--app-image"     app-path
                      "--name"          app-name
                      "--app-version"   ver
                      "--dest"          dest
                      "--vendor"        "LouD"
                      "--description"   "USBSID-Configuration Tool"
                      "--copyright"     "Copyright 2024-2026 LouD, GPL-3.0-or-later"])
          (println (str "Package created in " dest "/")))
        ; Non-mac: single jpackage call as before.
        (do
          (println (str "\nPackaging as " pkg-type " -> " dest "/..."))
          (jpackage! (into ["jpackage" "--type" pkg-type "--dest" dest] common-args))
          (println (str "Package created in " dest "/"))))))
  opts)

; ci

(defn tests
  "Run the unittests only"
  [opts]
  (test opts)
  opts)

(defn- ci*
  [opts]
  (test opts)
  (uber* opts)
  (write-launchers)
  opts)

(defn package
  "Create a platform-native package using jpackage, see `package*`.
  Local builds stamp the version with the date, see `with-version-stamp`."
  [opts]
  (with-version-stamp #(package* opts))
  opts)

(defn ci
  "Run full CI pipeline: tests + uberjar + launcher scripts.
  Local builds stamp the version with the date, see `with-version-stamp`."
  [opts]
  (with-version-stamp #(ci* opts))
  opts)

(defn release
  "Full release build: CI pipeline + platform package.
  Local builds stamp the version with the date, see `with-version-stamp`."
  [opts]
  (with-version-stamp #(do (ci* opts) (package* opts)))
  opts)
