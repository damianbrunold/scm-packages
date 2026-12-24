---
title: "(image exif): the EXIF data of photos"
part: libraries
order: 1043
libraries: (image exif)
summary: Reading the date, camera, settings and place of a photo from JPEG, PNG, WebP, TIFF, HEIC and AVIF files; values as Scheme numbers and as text; changing and removing single fields; preparing photos for the web without place and camera; thumbnails; sorting and renaming photos by date.
---
# (image exif): the EXIF data of photos

Cameras and phones write into every photo when and where it was taken, and
with which settings. `(image exif)` reads that data, changes it and removes
it. The picture itself is never decoded or compressed again.

```scheme
(import (scheme base) (scheme write) (scm image) (image exif))
```

## Reading

`read-exif` takes a file name, or a bytevector with the contents of a file. The
result is an association list:

```scheme no-test
(read-exif "photo.jpg")
;; => ((make . "NIKON CORPORATION") (model . "NIKON D5") (orientation . 1)
;;     (exposure-time . 1/250) (f-number . 14/5) (iso . 400) ...)
```

Only the parts of the file with the data are read, so going through a large
folder is fast.

The examples here make their own photo: an empty picture, which then gets the
data of a camera. `update-exif` is explained below.

```scheme
(define photo
  (update-exif (image->jpeg (make-image 60 40))
               '((make . "Acme")
                 (model . "Acme One")
                 (orientation . 1)
                 (date-time-original . "2024-05-01T12:30:00")
                 (exposure-time . 1/250)
                 (f-number . 2.8)
                 (iso . 400)
                 (focal-length . 50)
                 (gps . (47.3769 8.5417 408)))))

(define exif (read-exif photo))
(exif-ref exif 'model)                      ;; => "Acme One"
(exif-ref exif 'iso)                        ;; => 400
(exif-ref exif 'artist)                     ;; => #f
(exif-ref exif 'artist "unknown")           ;; => "unknown"
```

A photo without EXIF data gives the empty list. Something that isn't an image
is an error:

```scheme
(read-exif (image->png (make-image 2 2)))   ;; => ()
(read-exif (string->utf8 "just some text")) ;; => error
```

The names are those of the EXIF standard, in Scheme's spelling: `DateTimeOriginal`
is `date-time-original`. `(read-exif photo 'all)` also has the fields without a
known name, under their number, and the camera's own notes as `maker-note`.

## Numbers and text

Numbers are exact, as the camera wrote them. That's good for calculating,
but not for showing. `exif-format` makes the usual text of a value:

```scheme
(exif-ref exif 'exposure-time)              ;; => 1/250
(exif-ref exif 'f-number)                   ;; => 14/5
(exif-format 'exposure-time 1/250)          ;; => "1/250 s"
(exif-format 'f-number 14/5)                ;; => "f/2.8"
(exif-format 'focal-length 50)              ;; => "50 mm"
```

So a list of everything is short:

```scheme
(for-each (lambda (key)
            (display key)
            (display ": ")
            (display (exif-format key (exif-ref exif key)))
            (newline))
          '(model exposure-time f-number))
;; prints: model: Acme One
;; prints: exposure-time: 1/250 s
;; prints: f-number: f/2.8
```

## When and where

`exif-time` gives the time a photo was taken in the ISO form, which sorts
correctly as text and which `(scm datetime)` can calculate with. With `'digitized` or
`'modified` it's one of the other two times in the data.

```scheme
(exif-time exif)                            ;; => "2024-05-01T12:30:00"
(exif-time '())                             ;; => #f
```

`exif-location` puts the many GPS fields together: latitude and longitude in
degrees, negative in the south and west, and the altitude in metres if it's
known. Without a place the result is `#f`.

```scheme
(define place (exif-location exif))
(/ (round (* 10000 (car place))) 10000)     ;; => 47.3769
(/ (round (* 10000 (cadr place))) 10000)    ;; => 8.5417
(exif-location '())                         ;; => #f
```

## Changing

`update-exif` takes the bytes of a JPEG, PNG or WebP and a list with only the
changes, and returns the new bytes. `#f` removes a field:

```scheme
(define signed
  (update-exif photo '((artist . "Ada Löwe")
                       (copyright . "© 2024 Ada Löwe")
                       (model . #f))))

(exif-ref (read-exif signed) 'artist)       ;; => "Ada Löwe"
(exif-ref (read-exif signed) 'model)        ;; => #f
(exif-ref (read-exif signed) 'iso)          ;; => 400
```

`gps` stands for all fields of the place. Its value is a list with latitude,
longitude and perhaps altitude, or `#f`:

```scheme
(define nowhere (update-exif photo '((gps . #f))))
(exif-location (read-exif nowhere))         ;; => #f
```

What was removed is really gone, as the data is written anew. A wrong name or
value is an error, and nothing is written:

```scheme
(update-exif photo '((artits . "Ada")))     ;; => error
(update-exif photo '((iso . "high")))       ;; => error
```

`update-exif!` does the same with a file. With a third argument, the result
goes into another file:

```scheme no-test
(update-exif! "photo.jpg" '((artist . "Ada Löwe")))
(update-exif! "photo.jpg" '((gps . #f)) "photo-to-share.jpg")
```

A camera with a wrong clock is a common case. `(scm datetime)` calculates
with seconds, so this moves the time of a photo by an hour:

```scheme
(import (scm datetime))

(define (add-seconds image seconds)
  (let* ((old (parse-iso8601 (exif-time (read-exif image))))
         (new (format-iso8601 (+ old seconds))))
    (update-exif image `((date-time-original . ,(substring new 0 19))))))

(exif-time (read-exif (add-seconds photo 3600)))  ;; => "2024-05-01T13:30:00"
```

## Photos for the web

A photo on a web page shouldn't tell where you live. `strip-metadata` removes
the EXIF data, but also what other programs may have added: XMP, IPTC,
comments, and data after the end of the picture.

```scheme
(define clean (strip-metadata (update-exif photo '((orientation . 6)))))
(read-exif clean)                           ;; => ((orientation . 6))
```

The orientation says how to turn the picture, so it stays, unless it's the
normal one. The colour profile stays, too. For files there's `strip-metadata!`:

```scheme no-test
(strip-metadata! "photo.jpg" "web/photo.jpg")
```

## Thumbnails

Most cameras put a small JPEG into the EXIF data. It's a quick way to an
overview of a folder, because the large picture isn't needed.

```scheme
(define small (image->jpeg (make-image 16 12)))
(define with-thumbnail (update-exif photo `((thumbnail . ,small))))

(image-width (image-decode (read-exif-thumbnail with-thumbnail)))  ;; => 16
(read-exif-thumbnail photo)                                        ;; => #f
```

If you edit a picture, its thumbnail still shows the old one. Remove
it with `(thumbnail . #f)`, or put in a new one as above.

## Scripts

Two examples come with the package:

- [show-exif.scm](../examples/show-exif.scm) shows the EXIF data of photos.
- [photos-by-date.scm](../examples/photos-by-date.scm) copies photos to names
  with their date, such as `2024-05-01_12-30-00.jpg`.
