#!/bin/bash
NAME=kino VERSION=0.1.0 REVISION=1
SUMMARY="Kino, a film player"
DESCRIPTION="Plays films and video with the system's Media Kit, in a window \
or on the full screen, and sends them to an Apple TV over AirPlay."
CATEGORIES="video"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run on Haiku from sente-os/packages, which has lib.sh: this folder is its
# packages/kino, and this repository its src/kino.
ocaml_libraries
opam exec -- dune build --profile release bin/kino.exe > "$WORK/build.log" 2>&1
APP=$STAGE$PREFIX/apps/Kino
mkdir -p "$(dirname "$APP")"
cp _build/default/bin/kino.exe "$APP"
chmod 755 "$APP"
rc -o "$WORK/Kino.rsrc" "$REPO/packages/$NAME/Kino.rdef" \
	"$REPO/packages/$NAME/Icon.rdef"
xres -o "$APP" "$WORK/Kino.rsrc"
mimeset -f "$APP"

MENU=$STAGE$PREFIX/data/deskbar/menu/Applications
mkdir -p "$MENU"
ln -s ../../../../apps/Kino "$MENU/Kino"
# Zarith, which AirPlay's pairing counts with, links GMP.
create_package lib:libgmp
