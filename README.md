# Kino

**A video player for [Haiku](https://www.haiku-os.org).**

Kino plays video files, in a window or on the full screen, with embedded or
external subtitles and a choice of audio and video tracks. Its controls float
over the picture or sit below it, and it remembers where each film was left.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/kino/ci.yml?branch=main&label=ci)](https://github.com/sente-os/kino/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/kino?label=release)](https://github.com/sente-os/kino/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/kino/screenshot-1.png" width="820" alt="Kino playing Big Buck Bunny, its controls under the picture"></p>

## Features

- **Controls your way**: floating over the picture, or under it as MediaPlayer's are.
- **Where you left it**: a film starts again from there.
- **Subtitles**: those inside a Matroska or MP4 file, or a SubRip, WebVTT or ASS file beside it, named as the film is: `Film.en.srt`.
- **Tracks**: the film's audio and video, chosen from the Playback menu.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/kino/screenshot-2.png" width="820" alt="Kino playing Big Buck Bunny, its controls floating over the picture"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install kino
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install kino
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

The film in the screenshots is Big Buck Bunny, © 2008 Blender Foundation,
[peach.blender.org](https://peach.blender.org), under CC BY 3.0.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
