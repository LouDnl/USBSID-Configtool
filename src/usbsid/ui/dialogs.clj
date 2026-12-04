;; USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
;; or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
;; computer, phone or ASID supporting player.
;;
;; dialogs.clj (Configtool)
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

(ns usbsid.ui.dialogs
  "Modal dialog helpers, call from any thread"
  (:require
   [usbsid.ui.css :as css])
  (:import
   [javafx.application Platform]
   [javafx.scene.control Alert Alert$AlertType ButtonType CheckBox]
   [javafx.scene.layout Region]
   [javafx.stage Stage Window]))


;;; Styling

(defn- main-window
  "Return first showing app stage, or nil"
  []
  (first (filter #(and (instance? Stage %) (.isShowing ^Window %))
                 (Window/getWindows))))

(defn- c64-style!
  "Attach app stylesheets and owner to `alert`"
  [^Alert alert]
  (let [pane (.getDialogPane alert)]
    (.addAll (.getStylesheets pane) ^java.util.Collection css/stylesheets)
    (.add (.getStyleClass pane) "c64-dialog")
    ;; Grow height to wrapped text, avoid GTK ellipsis
    (.setMinHeight pane Region/USE_PREF_SIZE))
  (when-let [owner (main-window)]
    (.initOwner alert owner)))


;;; Dialogs

(defn confirm!
  "Show a modal confirm dialog on the FX thread. Call `on-ok` (no args) when
   the user accepts. Return nil."
  [title message on-ok]
  (Platform/runLater
   (fn []
     (let [alert (Alert. Alert$AlertType/CONFIRMATION message
                         (into-array ButtonType [ButtonType/OK ButtonType/CANCEL]))]
       (.setTitle alert title)
       (.setHeaderText alert nil)
       (.setGraphic alert nil)
       (c64-style! alert)
       (let [res (.showAndWait alert)]
         (when (and (.isPresent res) (= ButtonType/OK (.get res)))
           (on-ok))))))
  nil)

(defn info-opt-out!
  "Show a modal info dialog with a checkbox labelled `opt-label` on the FX
   thread. Call `on-opt-out` (no args) when the box was ticked on close.
   Return nil."
  [title message opt-label on-opt-out]
  (Platform/runLater
   (fn []
     (let [alert (Alert. Alert$AlertType/INFORMATION message
                         (into-array ButtonType [ButtonType/OK]))
           box   (CheckBox. opt-label)]
       (.setTitle alert title)
       (.setHeaderText alert nil)
       (.setGraphic alert box)
       (c64-style! alert)
       (.showAndWait alert)
       (when (.isSelected box)
         (on-opt-out)))))
  nil)
