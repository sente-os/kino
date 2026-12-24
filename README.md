# Kino

**A video player for [Haiku](https://www.haiku-os.org).**

Kino brings the feel of a cinema to your desktop. It is a lightweight, elegant
player with nothing to distract you.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/kino/ci.yml?branch=main&label=ci)](https://github.com/sente-os/kino/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/kino?label=release)](https://github.com/sente-os/kino/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/kino/screenshot-2.png" width="820" alt="Kino playing Big Buck Bunny, its controls floating over the picture"></p>

## Features

- **Carry on where you stopped**: stop halfway, and next time the film starts where you left it.
- **Controls where you want them**: over the picture, or always in sight below it.
- **Subtitles find their film**: save them beside it under the same name, as `Film.en.srt`, and Kino picks them up. SubRip, WebVTT and ASS files work, and so do text subtitles inside MKV and MP4 films.
- **Your language**: where a film has several, choose the one you hear and the one you read.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/kino/screenshot-1.png" width="820" alt="Kino playing Big Buck Bunny, its controls under the picture"></p>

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
