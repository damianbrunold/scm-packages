---
title: "(audio tags): title, artist and cover of music files"
part: libraries
order: 1044
libraries: (audio tags)
summary: Reading title, artist, album, track and other tags of MP3, FLAC, M4A, Ogg Vorbis and Opus files with the same names for all; several values and tags of your own; duration and bitrate; cover pictures; changing and removing tags without touching the sound; listing a music folder and tagging files from their names.
---
# (audio tags): title, artist and cover of music files

An MP3 has its tags in ID3, a FLAC in Vorbis comments, an M4A in the items of
iTunes. `(audio tags)` reads and changes them all with the same names.

```scheme
(import (scheme base) (scheme write) (audio tags))
```

## Reading

`read-audio-tags` takes a file name, or a bytevector with the contents of a
file, and returns an association list:

```scheme no-test
(read-audio-tags "song.mp3")
;; => ((title . "Halo") (artist . "Ada") (album . "Rings") (genre . "Jazz")
;;     (date . "2024-05-01") (track . 3) (track-total . 12))
```

For the examples here we make a short MP3 of silence, and give it some tags.
`update-audio-tags` is explained below.

```scheme
;; one frame: 26 ms of silence
(define frame
  (bytevector-append (bytevector #xFF #xFB #x90 0) (make-bytevector 413 0)))

(define silence
  (let loop ((n 100) (sound (bytevector)))
    (if (= n 0) sound (loop (- n 1) (bytevector-append sound frame)))))

(define song
  (update-audio-tags silence
                     '((title . "Halo")
                       (artist "Ada" "Grace")
                       (album . "Rings")
                       (track . 3)
                       (track-total . 12)
                       (date . "2024-05-01"))))

(define tags (read-audio-tags song))
(audio-tag-ref tags 'title)                 ;; => "Halo"
(audio-tag-ref tags 'track)                 ;; => 3
(audio-tag-ref tags 'genre)                 ;; => #f
(audio-tag-ref tags 'genre "unknown")       ;; => "unknown"
```

A song can have several artists or genres. Then the key is in the list several
times: `audio-tag-ref` gives the first value, `audio-tag-values` all of them.

```scheme
(audio-tag-ref tags 'artist)                ;; => "Ada"
(audio-tag-values tags 'artist)             ;; => ("Ada" "Grace")
(audio-tag-values tags 'composer)           ;; => ()
```

## The names

| what | keys |
|---|---|
| names | `title`, `subtitle`, `album`, `grouping` |
| people | `artist`, `album-artist`, `composer`, `lyricist`, `conductor`, `remixer`, `publisher` |
| numbers | `track`, `track-total`, `disc`, `disc-total`, `bpm` |
| dates | `date`, `original-date`: strings such as `"2024"` or `"2024-05-01"` |
| kind | `genre`, `mood`, `initial-key`, `language`, `compilation` (`#t` or missing) |
| texts | `comment`, `lyrics`, `copyright`, `isrc`, `encoder`, `encoded-by` |
| sorting | `title-sort`, `artist-sort`, `album-sort`, `album-artist-sort`, `composer-sort` |

All other tags have their own name as a string, such as
`"MusicBrainz Album Id"`. Upper and lower case make no difference there. You
can use such names for tags of your own:

```scheme
(define rated (update-audio-tags song '(("My Rating" . "great"))))
(audio-tag-ref (read-audio-tags rated) "my rating")   ;; => "great"
```

## Duration and bitrate

`read-audio-properties` tells what the sound is like:

```scheme
(define properties (read-audio-properties song))
(cdr (assq 'format properties))             ;; => mp3
(cdr (assq 'sample-rate properties))        ;; => 44100
(cdr (assq 'bitrate properties))            ;; => 128000
(round (cdr (assq 'duration properties)))   ;; => 3.0
```

The duration is in seconds. It's missing if the file does not say it, so ask
with `assq` first when the files come from anywhere.

## Changing

`update-audio-tags` takes the bytes of an MP3, FLAC or M4A and a list with only
the changes, and returns the new bytes. A list of values gives a tag several,
and `#f` removes it:

```scheme
(define changed
  (update-audio-tags song '((title . "Halo (live)")
                            (genre "Jazz" "Live")
                            (date . #f))))

(define new (read-audio-tags changed))
(audio-tag-ref new 'title)                  ;; => "Halo (live)"
(audio-tag-values new 'genre)               ;; => ("Jazz" "Live")
(audio-tag-ref new 'date)                   ;; => #f
(audio-tag-ref new 'album)                  ;; => "Rings"
```

The sound stays the same, bit for bit. A wrong name or value is an error:

```scheme
(update-audio-tags song '((titel . "Halo")))   ;; => error
(update-audio-tags song '((track . "3")))      ;; => error
```

`update-audio-tags!` does the same with a file. With a third argument, the
result goes into another file:

```scheme no-test
(update-audio-tags! "song.mp3" '((genre . "Jazz")))
(update-audio-tags! "song.mp3" '((comment . #f)) "copy.mp3")
```

Ogg files can only be read.

## Covers

`read-audio-pictures` returns the pictures in a file, and the key `pictures`
sets them. `make-picture` makes one from the bytes of a JPEG or PNG:

```scheme
(import (scm image))

(define cover (image->png (make-image 20 20)))
(define with-cover
  (update-audio-tags song `((pictures ,(make-picture cover)))))

(define picture (car (read-audio-pictures with-cover)))
(picture-type picture)                      ;; => front-cover
(picture-mime-type picture)                 ;; => "image/png"
(equal? (picture-data picture) cover)       ;; => #t
(read-audio-pictures song)                  ;; => ()
```

`(make-picture bytes 'back-cover "The back")` has another type and a
description. M4A files store neither: all pictures there are covers. To
remove the pictures, use `(pictures . #f)`.

## Things to know

- **ID3 versions.** An MP3 keeps the version it has, as old players only know
  ID3v2.3. There, `original-date` is only a year for most programs, and
  several artists are separated by a zero, which some programs don't expect.
- **ID3v1**, the old tag at the end of an MP3, is only read for what ID3v2
  doesn't have. If a file has one, a change adapts it as well.
- **Space.** A tag leaves some free space behind it, so later changes often
  don't change the size of the file.

## Scripts

Two examples come with the package:

- [music-list.scm](../examples/music-list.scm) lists the music in a folder with
  artist, title and duration, as CSV.
- [tags-from-names.scm](../examples/tags-from-names.scm) sets artist, track and
  title from names such as `Ada - 03 - Halo.mp3`.
