# audio-tags

Title, artist, album, cover: `(audio tags)` reads and changes the tags of music
files, with the same names for all formats, in pure Scheme.

```sh
scm install audio-tags       # needs dabscm 3.0.0
```

The tutorial is [docs/audio-tags.md](docs/audio-tags.md).

```scheme
(import (scheme base) (audio tags))

(define tags (read-audio-tags "song.mp3"))
(audio-tag-ref tags 'title)          ; => "Halo"
(audio-tag-values tags 'artist)      ; => ("Ada" "Grace")
(audio-tag-ref tags 'track)          ; => 3

(read-audio-properties "song.mp3")
; => ((format . mp3) (duration . 215.4) (bitrate . 192000)
;     (sample-rate . 44100) (channels . 2))

(update-audio-tags! "song.mp3" '((genre . "Jazz") (comment . #f)))
```

| format | tags | read | change |
|---|---|---|---|
| MP3 | ID3v2.2, 2.3, 2.4 and ID3v1 | yes | yes |
| FLAC | Vorbis comments | yes | yes |
| M4A (AAC, ALAC) | iTunes items | yes | yes, if not fragmented |
| Ogg Vorbis, Opus | Vorbis comments | yes | no |

## What changing a file means

- The sound stays the same, bit for bit.
- Everything that is not named in the changes stays, also tags this library
  does not know: ratings, play counts, data of other programs.
- An MP3 keeps its version of ID3, as some players only know 2.3. Version 2.2
  becomes 2.3, and a file without tags gets 2.4. An ID3v1 tag is adapted if
  there is one, but none is added.
- With `update-audio-tags!`, the file is replaced in one step at the end, so an
  error leaves it as it was. A damaged file is refused.
