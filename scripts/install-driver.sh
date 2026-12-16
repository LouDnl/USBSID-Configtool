#!/usr/bin/env bash
# USBSID-Pico is a RPi Pico (RP2040/RP2350) based board for interfacing one
# or two MOS SID chips and/or hardware SID emulators over (WEB)USB with your
# computer, phone or ASID supporting player.
#
# install-driver.sh (Configtool build script)
# This file is part of USBSID-Configtool (https://github.com/LouDnl/USBSID-Configtool)
# File author: LouD
#
# USBSID-Configtool
# Copyright (C) 2024-2026  LouD
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program. If not, see <http://www.gnu.org/licenses/>.
#
# Additional permission under GNU GPL version 3 section 7
#
# If you modify this Program, or any covered work, by linking or combining it
# with Clojure or any other library licensed under the Eclipse Public License
# 1.0 or 2.0 (or a modified version of such a library), containing parts
# covered by the terms of the Eclipse Public License, the licensors of this
# Program grant you additional permission to convey the resulting work.
# Corresponding Source for a non-source form of such a combination shall
# include the source code for the parts of those libraries used as well as
# that of the covered work.

# Install the newest USBSID Java driver from assets/driver/ into the local Maven
# repo. The driver is not on Maven Central.
#
# The version comes from the jar file names in assets/driver/, newest by version
# sort, so a new driver only needs its jar and pom added there. The version in
# deps.edn must match it: the script stops when it does not.
#
# Usage: ./scripts/install-driver.sh

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"
SRC_DIR="${REPO_ROOT}/assets/driver"
ARTIFACT="usbsid-usb-driver-library-java"

jar=$(cd "$SRC_DIR" && ls "${ARTIFACT}"-*.jar 2>/dev/null | sort -V | tail -n 1)
[ -n "$jar" ] || { echo "ERROR: no ${ARTIFACT}-*.jar in ${SRC_DIR}" >&2; exit 1; }
ver="${jar#"${ARTIFACT}"-}"
ver="${ver%.jar}"
pom="${ARTIFACT}-${ver}.pom"
[ -f "${SRC_DIR}/${pom}" ] || { echo "ERROR: no ${pom} next to ${jar}" >&2; exit 1; }

if ! grep -Eq "usbsid/${ARTIFACT}[[:space:]]+\{:mvn/version \"${ver}\"\}" "${REPO_ROOT}/deps.edn"; then
  echo "ERROR: newest driver in assets/driver is ${ver}, deps.edn asks for another version" >&2
  exit 1
fi

dest="${HOME}/.m2/repository/usbsid/${ARTIFACT}/${ver}"
mkdir -p "$dest"
cp "${SRC_DIR}/${jar}" "${SRC_DIR}/${pom}" "$dest/"
echo "Installed ${ARTIFACT} ${ver} into ${dest}"
