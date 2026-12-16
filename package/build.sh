#!/bin/bash
NAME=kino VERSION=0.1.0 REVISION=1
SUMMARY="Kino, a film player"
DESCRIPTION="Plays films and video with the system's Media Kit, in a window \
or on the full screen, and sends them to an Apple TV over AirPlay."
CATEGORIES="video"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/kino, and this repository its src/kino.
ocaml_program bin/kino.exe apps/Kino Kino.rdef Icon.rdef

deskbar_menu Kino
create_package
