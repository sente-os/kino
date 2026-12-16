# Kino

Plays films, for [Haiku](https://www.haiku-os.org) and
[air/OS](https://airos.works), and sends them to an Apple TV.

![Kino on the desktop](https://raw.githubusercontent.com/sente-os/packages/main/registry/kino/screenshot-1.png)

Drop a film on its window, or open one from the File menu, and it plays,
in the window or on the full screen. Its controls float over the picture
and fade while it plays, or sit under it, as MediaPlayer's do, when View is
set to Classic.

The Playback menu chooses the film's audio and video track, and its
subtitles, as MediaPlayer's does; the speech bubble on the floating
controls chooses subtitles too. They are those inside the film, in a
Matroska or MP4 file, or a SubRip, WebVTT or ASS file beside it, named as
the film is, such as `Film.en.srt`.

With an Apple TV on the same network, AirPlay… in the Playback menu plays
the film there, from where it was, and the window becomes its remote. The
first time, the Apple TV shows a PIN to type in.

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install kino
```

On air/OS, 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install kino
```
