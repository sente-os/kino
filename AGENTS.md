# AGENTS.md

Kino is in OCaml: a film player for Haiku, on guitype, which also
sends a film to an Apple TV over AirPlay.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system: where there is no Haiku, its Media Kit is stubs that
refuse a call (`media/elsewhere_stubs.c`).

## Layout

```
media/         a film played from a file, decoded by the Media Kit in C++,
               and followed in OCaml
airplay/       AirPlay, without a window: devices found by multicast DNS,
               paired with as HomeKit pairs (SRP, TLV8, ChaCha20-Poly1305),
               and told to play a URL, in binary property lists
share/         a film served over HTTP, by byte ranges, to the device that
               plays it
films/         what is kept of the films seen, without the system
subtitles/     subtitles, read in OCaml, as the Media Kit leaves them out:
               from a film's Matroska or MP4 file, or from SubRip, WebVTT
               and ASS files beside it
screens/       its window: its bar and classic controls, its subtitles
               (subtitle.ml), and AirPlay's part in it (cast.ml); given the
               player, what reaches the devices, the clock and the settings
               folder
bin/           the program: the window, on this computer
bin/airplay/   airplay, a terminal program: find, pair and play, as the
               window does
test/          tests of airplay/, films/ and subtitles/, the pairing's against values
               worked out apart, in Python (vectors.ml); test_screens.ml uses the
               window with no display, player or device
package/       its package's recipe, for air/OS and Haiku
```

## Rules

- Pictures and sound are decoded by the Media Kit alone, and pictures kept
  in time by the sound. Subtitles are text, read in OCaml, as Haiku's
  FFmpeg reader gives none.
- On an Apple TV nothing is decoded here: the device fetches the film from
  this computer (`share/`), and the window is its remote.
- Only a device whose features say it plays video from a URL is offered.
  Devices are asked for from a port of Kino's own, so no responder of the
  system's is needed.
- A device is paired with once, by the PIN it shows; its keys are kept in
  `~/config/settings/Kino/AirPlay`, one file a device, readable by the user
  alone.

## Trying it

The window is tried in the guest, as any app is. AirPlay is not: the guest
is behind QEMU's NAT, which an Apple TV cannot reach back through to fetch
the film. It is tried from a real air/OS machine on the same network as the
Apple TV, or from the Mac with `bin/airplay/`, which is the same OCaml:

```sh
opam exec --switch=kino -- dune exec bin/airplay/airplay.exe -- find
opam exec --switch=kino -- dune exec bin/airplay/airplay.exe -- pair "Living Room"
opam exec --switch=kino -- dune exec bin/airplay/airplay.exe -- play "Living Room" film.mp4
```

## Releasing

A release is made by hand, *Release Kino* in its Actions, at the version
`package/build.sh` names: semantic, `0.2.0`, and new, the About's too.
`CHANGES.md` has an entry for it, which is its notes: a sentence saying what
the release is, then `### New`, `### Fixed` or `### Upgrading`. A change a
user meets adds its line there in the same commit, under `## Unreleased`
until the version is set.
