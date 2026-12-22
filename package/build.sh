#!/bin/bash
NAME=kino VERSION=0.1.3 REVISION=1
SUMMARY="A video player"
DESCRIPTION="Plays video files in a window or on the full screen, with subtitles \
and a choice of audio and video tracks, and remembers where you left each."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/kino https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/kino, and this repository its src/kino.
ocaml_program bin/kino.exe apps/Kino Kino.rdef Icon.rdef

deskbar_menu Kino
create_package
