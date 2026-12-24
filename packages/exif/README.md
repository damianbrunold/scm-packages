# exif

What a camera writes into its photos: when and where they were taken, with
which camera and settings. `(image exif)` reads it, changes it and removes it,
in pure Scheme and without decoding the picture.

```sh
scm install exif       # needs dabscm 3.0.0
```

The tutorial is [docs/image-exif.md](docs/image-exif.md).

```scheme
(import (scheme base) (image exif))

(define exif (read-exif "photo.jpg"))
(exif-ref exif 'model)            ; => "NIKON D5"
(exif-ref exif 'exposure-time)    ; => 1/250
(exif-time exif)                  ; => "2024-05-01T12:30:00"
(exif-location exif)              ; => (47.3769 8.5417 408.0), or #f

(update-exif! "photo.jpg" '((artist . "Ada") (gps . #f)))
(strip-metadata! "photo.jpg" "photo-for-the-web.jpg")
```

| format | read | change, strip |
|---|---|---|
| JPEG, PNG, WebP | yes | yes |
| TIFF and raw formats based on it, HEIC, AVIF | yes | no |

## What changing a photo means

- The picture itself stays the same, bit for bit: nothing is compressed again.
- Everything that is not named in the changes stays, also fields this library
  does not know and the camera's own notes (the MakerNote).
- Removed values are really gone: the EXIF data is written anew, without
  leftovers.
- With `update-exif!`, the file is replaced in one step at the end, so an error
  leaves it as it was. A damaged file is refused.

`strip-metadata` also removes XMP, IPTC and comments, and whatever follows the
picture. The colour profile stays, and so does the orientation, because without
them the photo would look different.

XMP and IPTC data is not read.
