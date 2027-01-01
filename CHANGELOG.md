# Changelog
Please refer to the [releases page](https://github.com/LouDnl/USBSID-Configtool/releases) for more information on version changes

#### Version: Unreleased
* Add a board selector when several USBSID-Pico boards are attached
* Add clone chip settings views with a SID type selector and chip sync per socket, needs firmware with clone commands
* Add FPGASID live view: read and write the live settings per SID, show diagnostics and the stored slots read only
* Add SIDEmu and SIDKick-pico settings, SIDKick-pico for regular and Ultimate64 firmware
* Add TESID chip type and a TESID view with SID type and chip sync, for chips without readback
* Add ARMSID and ARM2SID filter settings, show the ARM2SID emulation mode and address map read only
* Add PDsid and BackSID views with read only settings
* Add USB network settings to the NETWORK screen for USB network firmware: on/off switch, IP mode and static address
* Add MIDI UART in control on the MIDI screen
* Add a test tone panel on the SID tests screen: one second of pulse, sawtooth, triangle or noise on a chosen SID
* Add clock link, FMOpl SID selector and SID register reset, fix FMOpl write
* Add mute and unmute buttons for all SIDs on the debug screen
* Add a button that sets SIDKick-pico settings back to their defaults
* Add in-band config toggle
* Add a hotflip button on the features screen that swaps the SID addresses of both sockets at once, in every layout except mirrored
* Add a button on the features screen that toggles the audio switch, disabled while the audio switch is locked
* Add USB RX ringbuffer setting
* Add C64 MIDI app, MIDI UART in, clock link and network settings to INI files, without the WiFi password
* Add a question after `LOAD INI` to write all loaded settings to the connected board, firmware 0.7.0 and newer
* Add TESID filter mode and alternate waveform settings, write only and sent again after a type change on the TESID view
* Add a repair control for ARMSID and ARM2SID filter values stored out of range, and list only SID/1 and SID/2 on pin connection socket
* Add a PDF of the manual to release downloads
* Require a board choice with several boards attached, no board is preselected or remembered
* Reconnect to the same board after a lost link, save and reboot, MCU reset or clock link change
* Send network SSID, password and hostname complete, read the detect reply so later reads stay in step
* Refuse a network apply when the network config of the board is not read
* Refuse board actions when no board is connected instead of raising an error
* Stop a running C64 MIDI app before START, so START switches to the selected app
* Gate clone chip support on firmware version
* Match the FPGASID raw read to the firmware reply: full 8-byte unique id, stored slots at their firmware offsets
* Show the SID 2 io line on the SKPico view: read from the chip on regular firmware, fixed A5 on Ultimate64 firmware
* Align the clone chip SID type selectors with the socket selector, show the board SID type below the row label
* Show the PDsid firmware version in hex and decimal
* Update bundled Java driver to 1.3.4
* Always use the latest Java driver version from deps.edn and assets/driver
* Log the Java driver version at start
* Name each FPGASID read and write in the log
* Wrap long and changing texts in the GUI
* Set Linux window class to USBSID-Configtool, panels can pin a running app
* Publish a tagged build with failed platforms too, with the downloads that were built
* Build the macOS arm64 package on Gitea too, on an Intel Mac
* Fix RGB LED SID "off" saved as SID 1 in INI files
* Fix an error when a view redraws below an open hover popup

#### Version: 0.4.8
* Relicense from EPL-2.0 to GPL-3.0-or-later with a GPLv3 section 7 exception for Clojure and other EPL libraries
* AppImage: update information and .zsync on releases, GPG signature, AppStream metainfo, square icons
* AppImage: 103 MiB -> 43 MiB (trimmed Java runtime, no unused WebView/media/other-platform native libs)
* Update bundled Java driver to 1.2.1
* Fit window size and minimum size to small screens
* Drop no-op JavaFX --add-opens from packaged launchers

#### Version: 0.4.7
* Update bundled Java driver to 1.2
* Update CI build/release workflow

#### Version: 0.4.6
* Fix socket presets, add silent auto detect on preset selection

#### Version: 0.4.5
* Version bump only, no functional change

#### Version: 0.4.4
* Version bump only, no functional change

#### Version: 0.4.3
* Fix exception when setting a config item on v1.5 boards

#### Version: 0.4.2
* Fix presets throwing exceptions
* Fix CI release action matching tags by glob instead of regex

#### Version: 0.4.1
* Fix disable-autodetect setting for v1.5 boards
* Fix button popups, add a shared popup-hide key for common buttons and events that could throw after clicking
* Use disconnect events instead of only updating state on driver actions
* FPGASID config overview layout
* Fix unit tests

#### Version: 0.3.1
* Add FPGASID config parser and UI tab, plus SID navigation items
* Handle socket chip type changes: change event, connection state chip type, view refresh on change
* Add read-config command
* Update tool name

#### Version: 0.2.0
* First tagged release of the Clojure/cljfx GUI config tool
* Main window, config model and widgets for socket, clock, LED, feature and SID test configuration
* Java driver integration (usb4java/javax.usb) for USB CDC communication with USBSID-Pico
* Window state persistence via an EDN file in the user directory
* Save/import config as an INI file, compatible with `cfg_usbsid` files, with backward compatibility for older config/INI versions
* Firmware version check on connect
* Cross platform builds: Linux AppImage/zip, Windows MSI, macOS (Intel/Apple silicon) DMG, plus a driver-less Java JAR
* GitHub Actions CI with tagged build/release workflow and bundled driver artifact
* Unit test suite
