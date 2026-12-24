;; (image exif): reads and changes the EXIF data of images: JPEG, PNG and WebP,
;; and reads that of TIFF, camera raw files based on TIFF, HEIC and AVIF.
;;
;; EXIF data is a small TIFF file: a header with the byte order, and
;; directories (IFDs) with entries of a tag, a type, a count, and the value or
;; its offset. There are up to five: IFD0 (the image), Exif (the exposure),
;; GPS, Interop, and IFD1 (the thumbnail).
;;
;; A change writes the block anew, so nothing of a removed value stays in the
;; file. Only the maker's own data (MakerNote) has a fixed place: it contains
;; offsets from the start of the block, which would be wrong elsewhere.
(define-library (image exif)
  (import (scheme base)
          (scheme char)
          (scheme file)
          (scheme inexact)
          (srfi 1)
          (srfi 13)
          (srfi 95)
          (only (srfi 151) bitwise-and bitwise-xor)
          (scm bytevector)
          (scm charset)
          (only (scm fs) file-mode file-size move-file set-file-mode!)
          (scm random access))
  (export exif-format
          exif-location
          exif-ref
          exif-time
          read-exif
          read-exif-thumbnail
          strip-metadata
          strip-metadata!
          update-exif
          update-exif!)
  (begin

    ;; --- tags -------------------------------------------------------------

    ;; (key id type [kind]) of IFD0. kind: how a value that is only bytes is
    ;; read: version (4 digits), code (a number), comment (with its character
    ;; set in front), utf16 (as Windows writes it), date (text as well).
    (define image-tags
      '((image-width 256 long)
        (image-height 257 long)
        (bits-per-sample 258 short)
        (compression 259 short)
        (photometric-interpretation 262 short)
        (image-description 270 ascii)
        (make 271 ascii)
        (model 272 ascii)
        (orientation 274 short)
        (samples-per-pixel 277 short)
        (x-resolution 282 rational)
        (y-resolution 283 rational)
        (planar-configuration 284 short)
        (resolution-unit 296 short)
        (software 305 ascii)
        (date-time 306 ascii date)
        (artist 315 ascii)
        (host-computer 316 ascii)
        (white-point 318 rational)
        (primary-chromaticities 319 rational)
        (ycbcr-coefficients 529 rational)
        (ycbcr-sub-sampling 530 short)
        (ycbcr-positioning 531 short)
        (reference-black-white 532 rational)
        (rating 18246 short)
        (rating-percent 18249 short)
        (copyright 33432 ascii)
        (xp-title 40091 byte utf16)
        (xp-comment 40092 byte utf16)
        (xp-author 40093 byte utf16)
        (xp-keywords 40094 byte utf16)
        (xp-subject 40095 byte utf16)))

    (define exposure-tags
      '((exposure-time 33434 rational)
        (f-number 33437 rational)
        (exposure-program 34850 short)
        (spectral-sensitivity 34852 ascii)
        (iso 34855 short)
        (sensitivity-type 34864 short)
        (standard-output-sensitivity 34865 long)
        (recommended-exposure-index 34866 long)
        (iso-speed 34867 long)
        (exif-version 36864 undefined version)
        (date-time-original 36867 ascii date)
        (date-time-digitized 36868 ascii date)
        (offset-time 36880 ascii)
        (offset-time-original 36881 ascii)
        (offset-time-digitized 36882 ascii)
        (components-configuration 37121 undefined)
        (compressed-bits-per-pixel 37122 rational)
        (shutter-speed-value 37377 srational)
        (aperture-value 37378 rational)
        (brightness-value 37379 srational)
        (exposure-bias 37380 srational)
        (max-aperture-value 37381 rational)
        (subject-distance 37382 rational)
        (metering-mode 37383 short)
        (light-source 37384 short)
        (flash 37385 short)
        (focal-length 37386 rational)
        (subject-area 37396 short)
        (user-comment 37510 undefined comment)
        (sub-sec-time 37520 ascii)
        (sub-sec-time-original 37521 ascii)
        (sub-sec-time-digitized 37522 ascii)
        (temperature 37888 srational)
        (humidity 37889 rational)
        (pressure 37890 rational)
        (water-depth 37891 srational)
        (acceleration 37892 rational)
        (camera-elevation-angle 37893 srational)
        (flashpix-version 40960 undefined version)
        (color-space 40961 short)
        (pixel-x-dimension 40962 long)
        (pixel-y-dimension 40963 long)
        (related-sound-file 40964 ascii)
        (flash-energy 41483 rational)
        (focal-plane-x-resolution 41486 rational)
        (focal-plane-y-resolution 41487 rational)
        (focal-plane-resolution-unit 41488 short)
        (subject-location 41492 short)
        (exposure-index 41493 rational)
        (sensing-method 41495 short)
        (file-source 41728 undefined code)
        (scene-type 41729 undefined code)
        (cfa-pattern 41730 undefined)
        (custom-rendered 41985 short)
        (exposure-mode 41986 short)
        (white-balance 41987 short)
        (digital-zoom-ratio 41988 rational)
        (focal-length-35mm 41989 short)
        (scene-capture-type 41990 short)
        (gain-control 41991 short)
        (contrast 41992 short)
        (saturation 41993 short)
        (sharpness 41994 short)
        (subject-distance-range 41996 short)
        (image-unique-id 42016 ascii)
        (camera-owner-name 42032 ascii)
        (body-serial-number 42033 ascii)
        (lens-specification 42034 rational)
        (lens-make 42035 ascii)
        (lens-model 42036 ascii)
        (lens-serial-number 42037 ascii)
        (image-title 42038 ascii)
        (photographer 42039 ascii)
        (image-editor 42040 ascii)
        (camera-firmware 42041 ascii)
        (composite-image 42080 short)
        (gamma 42240 rational)))

    (define gps-tags
      '((gps-version-id 0 byte)
        (gps-latitude-ref 1 ascii)
        (gps-latitude 2 rational)
        (gps-longitude-ref 3 ascii)
        (gps-longitude 4 rational)
        (gps-altitude-ref 5 byte)
        (gps-altitude 6 rational)
        (gps-time-stamp 7 rational)
        (gps-satellites 8 ascii)
        (gps-status 9 ascii)
        (gps-measure-mode 10 ascii)
        (gps-dop 11 rational)
        (gps-speed-ref 12 ascii)
        (gps-speed 13 rational)
        (gps-track-ref 14 ascii)
        (gps-track 15 rational)
        (gps-img-direction-ref 16 ascii)
        (gps-img-direction 17 rational)
        (gps-map-datum 18 ascii)
        (gps-dest-latitude-ref 19 ascii)
        (gps-dest-latitude 20 rational)
        (gps-dest-longitude-ref 21 ascii)
        (gps-dest-longitude 22 rational)
        (gps-dest-bearing-ref 23 ascii)
        (gps-dest-bearing 24 rational)
        (gps-dest-distance-ref 25 ascii)
        (gps-dest-distance 26 rational)
        (gps-processing-method 27 undefined comment)
        (gps-area-information 28 undefined comment)
        (gps-date-stamp 29 ascii)
        (gps-differential 30 short)
        (gps-h-positioning-error 31 rational)))

    (define tag-key car)
    (define tag-id cadr)
    (define tag-type caddr)
    (define (tag-kind tag) (and (pair? (cdddr tag)) (cadddr tag)))

    ;; IFD0 and Exif share one set of numbers, and some programs put a tag
    ;; into the wrong one of the two
    (define main-tags (append image-tags exposure-tags))

    (define (find-tag tags id) (find (lambda (t) (= (tag-id t) id)) tags))

    (define exif-pointer 34665)
    (define gps-pointer 34853)
    (define interop-pointer 40965)
    (define maker-note 37500)
    (define sub-ifds 330)
    (define strip-offsets 273)
    (define thumbnail-offset 513)
    (define thumbnail-length 514)

    ;; --- bytes ------------------------------------------------------------

    ;; Where the bytes come from: a bytevector or an open file. (read pos n)
    ;; returns at most n bytes, fewer at the end.
    (define-record-type source
      (make-source size read)
      source?
      (size source-size)
      (read source-read))

    (define (bytevector-source bv)
      (let ((size (bytevector-length bv)))
        (make-source size
                     (lambda (pos n)
                       (let ((start (min (max pos 0) size)))
                         (bytevector-copy bv start
                                          (min size (+ start n))))))))

    (define (read-at src pos n)
      (if (or (< pos 0) (<= n 0) (>= pos (source-size src)))
          (bytevector)
          (let
              ((bv ((source-read src) pos (min n (- (source-size src) pos)))))
            (if (bytevector? bv) bv (bytevector)))))

    ;; the part of src from start on, as a source of its own
    (define (sub-source src start size)
      (let ((size (max 0 (min size (- (source-size src) start)))))
        (make-source size
                     (lambda (pos n)
                       (read-at src (+ start pos) (min n (- size pos)))))))

    ;; Calls proc with a source for image, a file name or a bytevector.
    (define (call-with-source image proc)
      (if (bytevector? image)
          (proc (bytevector-source image))
          (call-with-random-access-file image
            'read
            (lambda (f)
              (proc (make-source (random-access-file-size f)
                                 (lambda (pos n)
                                   (random-access-file-read f pos n))))))))

    (define (u8 bv i) (bytevector-u8-ref bv i))
    (define (u16 bv i order) (bytevector-u16-ref bv i order))
    (define (u32 bv i order) (bytevector-u32-ref bv i order))

    (define (bytes-at? bv pos string)
      (let ((n (string-length string)))
        (and (<= (+ pos n) (bytevector-length bv))
             (let loop ((i 0))
               (or (= i n)
                   (and (= (u8 bv (+ pos i))
                           (char->integer (string-ref string i)))
                        (loop (+ i 1))))))))

    (define (u16-bytes n order)
      (let ((bv (make-bytevector 2 0)))
        (bytevector-u16-set! bv 0 n order)
        bv))

    (define (u32-bytes n order)
      (let ((bv (make-bytevector 4 0)))
        (bytevector-u32-set! bv 0 n order)
        bv))

    (define (bytes-concatenate parts) (apply bytevector-append parts))

    ;; --- directories --------------------------------------------------------

    ;; An entry as stored: type is the number, data the bytes in the byte order
    ;; of the block, offset where they were (#f: in the entry itself).
    (define-record-type entry
      (make-entry id type count data offset)
      entry?
      (id entry-id)
      (type entry-type)
      (count entry-count)
      (data entry-data)
      (offset entry-offset))

    ;; The EXIF data of an image: lists of entries, and the thumbnail (a JPEG)
    ;; or #f.
    (define-record-type block
      (make-block order image exposure gps interop thumbnail-ifd thumbnail)
      block?
      (order block-order)
      (image block-image)
      (exposure block-exposure)
      (gps block-gps)
      (interop block-interop)
      (thumbnail-ifd block-thumbnail-ifd)
      (thumbnail block-thumbnail))

    (define (type-size type)
      (case type
        ((1 2 6 7 129) 1)
        ((3 8) 2)
        ((4 9 11 13) 4)
        ((5 10 12) 8)
        (else #f)))

    ;; -> (entries . offset of the next directory). Entries that make no sense
    ;; or lie outside of the data are left out.
    (define (read-directory src order pos)
      (let ((head (read-at src pos 2)))
        (if (or (< pos 8) (< (bytevector-length head) 2))
            (cons '() 0)
            (let* ((n (u16 head 0 order))
                   (table (read-at src (+ pos 2) (+ (* 12 n) 4)))
                   (n (min n (quotient (bytevector-length table) 12)))
                   (end (* 12 n)))
              (cons (filter-map (lambda (i)
                                  (read-entry src order table (* 12 i)))
                                (iota n))
                    (if (<= (+ end 4) (bytevector-length table))
                        (u32 table end order)
                        0))))))

    (define (read-entry src order table i)
      (let* ((type (u16 table (+ i 2) order))
             (count (u32 table (+ i 4) order))
             (unit (type-size type))
             (size (and unit (* unit count))))
        (and size
             (> count 0)
             (<= size (source-size src))
             (let* ((offset (and (> size 4) (u32 table (+ i 8) order)))
                    (data (if offset
                              (read-at src offset size)
                              (bytevector-copy table (+ i 8) (+ i 8 size)))))
               (and (= (bytevector-length data) size)
                    (make-entry (u16 table i order)
                                type
                                count
                                data
                                offset))))))

    (define (find-entry entries id)
      (find (lambda (e) (= (entry-id e) id)) entries))

    ;; the first number of an entry with whole numbers, or #f
    (define (entry-integer entries id order)
      (let ((e (find-entry entries id)))
        (and e
             (case (entry-type e)
               ((3) (u16 (entry-data e) 0 order))
               ((4 13) (u32 (entry-data e) 0 order))
               (else #f)))))

    ;; src: a source that begins with the TIFF header -> a block or #f
    (define (read-block src)
      (let* ((head (read-at src 0 8))
             (order (cond ((< (bytevector-length head) 8) #f)
                          ((bytes-at? head 0 "II") 'little)
                          ((bytes-at? head 0 "MM") 'big)
                          (else #f))))
        (and order
             ;; 42; Panasonic and Olympus raw files have numbers of their own
             (memv (u16 head 2 order) '(42 #x55 #x4F52 #x5352))
             (let* ((d0 (read-directory src order (u32 head 4 order)))
                    (image (car d0))
                    (sub (lambda (entries pointer)
                           (let ((pos (entry-integer entries pointer order)))
                             (if pos
                                 (car (read-directory src order pos))
                                 '()))))
                    (exposure (sub image exif-pointer))
                    (gps (sub image gps-pointer))
                    (interop (sub exposure interop-pointer))
                    (d1 (if (= (cdr d0) 0)
                            '()
                            (car (read-directory src order (cdr d0)))))
                    (start (entry-integer d1 thumbnail-offset order))
                    (size (entry-integer d1 thumbnail-length order))
                    (thumbnail (and start size (read-at src start size)))
                    (thumbnail (and thumbnail
                                    (> (bytevector-length thumbnail) 3)
                                    (= (u8 thumbnail 0) #xFF)
                                    (= (u8 thumbnail 1) #xD8)
                                    thumbnail)))
               (make-block order
                           (without image exif-pointer gps-pointer)
                           (without exposure interop-pointer)
                           gps
                           interop
                           (without d1 thumbnail-offset thumbnail-length)
                           thumbnail)))))

    (define (without entries . ids)
      (remove (lambda (e) (memv (entry-id e) ids)) entries))

    ;; --- values -------------------------------------------------------------

    (define (clean-text string)
      (let ((end (string-index string #\null)))
        (string-trim-right (if end (substring string 0 end) string))))

    (define (decode-text data)
      (clean-text (bytevector->string/charset data 'auto)))

    ;; n/0 is infinite, 0/0 unknown
    (define (ratio n d)
      (cond ((not (= d 0)) (/ n d))
            ((= n 0) +nan.0)
            ((> n 0) +inf.0)
            (else -inf.0)))

    (define (decode-number data type i order)
      (case type
        ((3) (u16 data i order))
        ((8) (bytevector-s16-ref data i order))
        ((4 13) (u32 data i order))
        ((9) (bytevector-s32-ref data i order))
        ((5) (ratio (u32 data i order) (u32 data (+ i 4) order)))
        ((10)
         (ratio (bytevector-s32-ref data i order)
                (bytevector-s32-ref data (+ i 4) order)))
        ((11) (bytevector-ieee-single-ref data i order))
        ((12) (bytevector-ieee-double-ref data i order))
        ((6) (let ((n (u8 data i))) (if (> n 127) (- n 256) n)))
        (else (u8 data i))))

    ;; Programs disagree about the byte order of UTF-16 in comments. Most
    ;; characters have a zero byte, and where it is tells the order.
    (define (utf16-order data start order)
      (let loop ((i start) (even 0) (odd 0))
        (if (< (+ i 1) (bytevector-length data))
            (loop (+ i 2)
                  (if (= (u8 data i) 0) (+ even 1) even)
                  (if (= (u8 data (+ i 1)) 0) (+ odd 1) odd))
            (cond ((> even odd) "utf-16be")
                  ((< even odd) "utf-16le")
                  ((eq? order 'big) "utf-16be")
                  (else "utf-16le")))))

    (define (decode-comment data order)
      (let ((n (bytevector-length data)))
        (cond ((< n 8) (decode-text data))
              ((bytes-at? data 0 "UNICODE")
               (let ((bom (and (>= n 10) (u16 data 8 'big))))
                 (clean-text (cond ((eqv? bom #xFEFF)
                                    (bytevector->string/charset data
                                                                "utf-16be"
                                                                10))
                                   ((eqv? bom #xFFFE)
                                    (bytevector->string/charset data
                                                                "utf-16le"
                                                                10))
                                   (else
                                    (bytevector->string/charset
                                     data
                                     (utf16-order data 8 order)
                                     8))))))
              ((or (bytes-at? data 0 "ASCII")
                   (bytes-at? data 0 "JIS")
                   (= (u8 data 0) 0))
               (decode-text (bytevector-copy data 8)))
              (else (decode-text data)))))

    ;; the value of an entry; tag: its description, or #f
    (define (entry-value e tag order)
      (let ((data (entry-data e))
            (type (entry-type e))
            (count (entry-count e))
            (kind (and tag (tag-kind tag))))
        (cond ((memv type '(2 129)) (decode-text data))
              ((eq? kind 'comment) (decode-comment data order))
              ((eq? kind 'utf16)
               (clean-text (bytevector->string/charset data "utf-16le")))
              ((and (eq? kind 'version) (= type 7)) (decode-text data))
              ((and (eq? kind 'code) (= type 7)) (u8 data 0))
              ((= type 7) data)
              ((= count 1) (decode-number data type 0 order))
              ((= type 1) data)
              (else (let ((unit (type-size type)))
                      (list->vector (map
                                     (lambda (i)
                                       (decode-number data type
                                                      (* i unit)
                                                      order))
                                     (iota count))))))))

    ;; --- finding the data in a file -------------------------------------------

    (define (image-format src)
      (let ((head (read-at src 0 16)))
        (cond ((< (bytevector-length head) 12) #f)
              ((and (= (u8 head 0) #xFF) (= (u8 head 1) #xD8)) 'jpeg)
              ((and (= (u8 head 0) #x89) (bytes-at? head 1 "PNG")) 'png)
              ((and (bytes-at? head 0 "RIFF") (bytes-at? head 8 "WEBP"))
               'webp)
              ((or (bytes-at? head 0 "II") (bytes-at? head 0 "MM")) 'tiff)
              ((bytes-at? head 4 "ftyp") 'heif)
              (else #f))))

    ;; A part of a file: a segment, chunk or box. The bytes from start to end
    ;; are all of it, those from body to body-end its contents.
    (define-record-type part
      (make-part type start body body-end end)
      part?
      (type part-type)
      (start part-start)
      (body part-body)
      (body-end part-body-end)
      (end part-end))

    (define (part-source src p)
      (sub-source src (part-body p) (- (part-body-end p) (part-body p))))

    ;; the segments of a JPEG before the image data; type: the marker
    (define (jpeg-segments src)
      (let loop ((pos 2) (acc '()))
        (let ((head (read-at src pos 4)))
          (cond ((or (< (bytevector-length head) 4)
                     (not (= (u8 head 0) #xFF)))
                 (reverse acc))
                ;; a fill byte
                ((= (u8 head 1) #xFF) (loop (+ pos 1) acc))
                ((memv (u8 head 1) '(#xDA #xD9)) (reverse acc))
                (else (let ((end (+ pos 2 (u16 head 2 'big))))
                        (if (> end (source-size src))
                            (reverse acc)
                            (loop end
                                  (cons
                                   (make-part (u8 head 1)
                                              pos
                                              (+ pos 4)
                                              end
                                              end)
                                   acc)))))))))

    (define (segment-named? src p marker name)
      (and (= (part-type p) marker)
           (bytes-at? (read-at src (part-body p) (string-length name))
                      0
                      name)))

    (define (exif-segment? src p) (segment-named? src p #xE1 "Exif\x0;"))

    ;; the chunks of a PNG
    (define (png-chunks src)
      (let loop ((pos 8) (acc '()))
        (let ((head (read-at src pos 8)))
          (if (< (bytevector-length head) 8)
              (reverse acc)
              (let* ((body (+ pos 8))
                     (body-end (+ body (u32 head 0 'big)))
                     (type (latin1->string (bytevector-copy head 4 8))))
                (if (> (+ body-end 4) (source-size src))
                    (reverse acc)
                    (let
                        ((acc (cons (make-part type pos body body-end
                                               (+ body-end 4))
                                    acc)))
                      (if (string=? type "IEND")
                          (reverse acc)
                          (loop (+ body-end 4) acc)))))))))

    ;; the chunks of a WebP
    (define (webp-chunks src)
      (let ((limit (webp-end src)))
        (let loop ((pos 12) (acc '()))
          (let ((head (read-at src pos 8)))
            (if (or (< (bytevector-length head) 8) (> (+ pos 8) limit))
                (reverse acc)
                (let* ((body (+ pos 8))
                       (size (u32 head 4 'little))
                       (body-end (+ body size))
                       (end (min (source-size src)
                                 (+ body-end (modulo size 2)))))
                  (if (> body-end limit)
                      (reverse acc)
                      (loop end
                            (cons (make-part
                                   (latin1->string (bytevector-copy head 0 4))
                                   pos
                                   body
                                   body-end
                                   end)
                                  acc)))))))))

    ;; the boxes between start and end of an ISO media file (HEIC, AVIF)
    (define (boxes src start end)
      (let loop ((pos start) (acc '()))
        (let ((head (read-at src pos 16)))
          (if (or (< (bytevector-length head) 8) (>= pos end))
              (reverse acc)
              (let* ((size (u32 head 0 'big))
                     (large? (and (= size 1) (= (bytevector-length head) 16)))
                     (size (cond (large?
                                  (+ (* (u32 head 8 'big) 4294967296)
                                     (u32 head 12 'big)))
                                 ((= size 0) (- end pos))
                                 (else size)))
                     (stop (+ pos size)))
                (if (or (< size 8) (> stop end))
                    (reverse acc)
                    (loop stop
                          (cons (make-part
                                 (latin1->string (bytevector-copy head 4 8))
                                 pos
                                 (+ pos (if large? 16 8))
                                 stop
                                 stop)
                                acc))))))))

    (define (find-part parts type)
      (find (lambda (p) (equal? (part-type p) type)) parts))

    ;; the source of the EXIF item of a HEIC or AVIF file, or #f
    (define (heif-exif src)
      (let* ((meta (find-part (boxes src 0 (source-size src)) "meta"))
             (inner (if meta
                        (boxes src (+ (part-body meta) 4) (part-end meta))
                        '()))
             (iinf (find-part inner "iinf"))
             (iloc (find-part inner "iloc"))
             (id (and iinf (heif-exif-item src iinf)))
             (extents (and id iloc (heif-extents src iloc id))))
        (and extents
             (pair? extents)
             (let* ((data (bytes-concatenate
                           (map (lambda (x) (read-at src (car x) (cdr x)))
                                extents)))
                    ;; the offset of the TIFF header comes first
                    (skip (if (>= (bytevector-length data) 4)
                              (+ 4 (u32 data 0 'big))
                              0)))
               (sub-source (bytevector-source data)
                           skip
                           (bytevector-length data))))))

    (define (heif-exif-item src iinf)
      (let* ((version (u8 (read-at src (part-body iinf) 1) 0))
             (first (+ (part-body iinf) (if (= version 0) 6 8))))
        (any (lambda (p)
               (let ((bv (read-at src (part-body p) 14)))
                 (and (string=? (part-type p) "infe")
                      (>= (bytevector-length bv) 12)
                      (cond ((and (= (u8 bv 0) 2) (bytes-at? bv 8 "Exif"))
                             (u16 bv 4 'big))
                            ((and (= (u8 bv 0) 3) (bytes-at? bv 10 "Exif"))
                             (u32 bv 4 'big))
                            (else #f)))))
             (boxes src first (part-end iinf)))))

    ;; -> ((position . size) ...) of the item id in the file, or #f
    (define (heif-extents src iloc id)
      (let* ((bv (read-at src
                          (part-body iloc)
                          (- (part-end iloc) (part-body iloc))))
             (version (u8 bv 0))
             (sizes (u16 bv 4 'big))
             (nibble (lambda (shift)
                       (modulo (quotient sizes (expt 16 shift)) 16)))
             (offset-size (nibble 3))
             (length-size (nibble 2))
             (base-size (nibble 1))
             (index-size (if (memv version '(1 2)) (nibble 0) 0))
             (id-size (if (= version 2) 4 2))
             (pos 6))
        (define (next! n)
          (let loop ((i 0) (value 0))
            (if (= i n)
                (begin
                  (set! pos (+ pos n))
                  value)
                (loop (+ i 1) (+ (* value 256) (u8 bv (+ pos i)))))))
        (let loop ((items (next! id-size)))
          (and (> items 0)
               (let* ((item (next! id-size))
                      (method (if (memv version '(1 2))
                                  (modulo (next! 2) 16)
                                  0))
                      (reference (next! 2))
                      (base (next! base-size))
                      (count (next! 2))
                      (extents (let extent ((i 0) (acc '()))
                                 (if (= i count)
                                     (reverse acc)
                                     (let*
                                         ((_ (next! index-size))
                                          (offset (next! offset-size))
                                          (size (next! length-size)))
                                       (extent
                                        (+ i 1)
                                        (cons (cons (+ base offset) size)
                                              acc)))))))
                 (if (= item id)
                     ;; method 0: offsets in the file
                     (and (= method 0) (= reference 0) extents)
                     (loop (- items 1))))))))

    ;; "Exif" and two zero bytes may stand before the TIFF header
    (define (skip-exif-name src)
      (if (bytes-at? (read-at src 0 6) 0 "Exif\x0;")
          (sub-source src 6 (source-size src))
          src))

    (define (image-block src)
      (let ((data (case (image-format src)
                    ((jpeg)
                     (let
                         ((p (find (lambda (p) (exif-segment? src p))
                                   (jpeg-segments src))))
                       (and p (part-source src p))))
                    ((png)
                     (let ((p (find-part (png-chunks src) "eXIf")))
                       (and p (part-source src p))))
                    ((webp)
                     (let ((p (find-part (webp-chunks src) "EXIF")))
                       (and p (part-source src p))))
                    ((tiff) src)
                    ;; a damaged box can lead anywhere
                    ((heif) (guard (e (else #f)) (heif-exif src)))
                    (else (error "not an image with a known format")))))
        (and data (read-block (skip-exif-name data)))))

    ;; --- reading --------------------------------------------------------------

    (define (read-exif image . options)
      "Syntax: (read-exif image ['all])
Library: (image exif)
Description: The EXIF data of image, a file name or a bytevector with the
  contents of a JPEG, PNG, WebP, TIFF, HEIC or AVIF file or of a camera raw
  file based on TIFF: an association list from symbols such as make,
  date-time-original, exposure-time or gps-latitude to strings, exact numbers,
  vectors of numbers, or bytevectors. A number the camera did not know
  (0/0) is +nan.0. Empty texts are left out. The list is empty if the image
  has no EXIF data. With 'all, tags without a name are included, with their
  number as the key, and the maker's data as maker-note. Only the needed
  parts of a file are read. Raises an error if image has another format.
Example:
  (read-exif \"photo.jpg\")
    => ((make . \"Canon\") (orientation . 1) (exposure-time . 1/125) ...)"
      (let ((all? (and (memq 'all options) #t))
            (b (call-with-source image image-block)))
        (if b (block->alist b all?) '())))

    (define (block->alist b all?)
      (define (convert entries tags)
        (filter-map (lambda (e)
                      (let* ((tag (find-tag tags (entry-id e)))
                             (key (cond
                                   (tag (tag-key tag))
                                   ((not all?) #f)
                                   ((= (entry-id e) maker-note) 'maker-note)
                                   (else (entry-id e))))
                             (value (and
                                     key
                                     (entry-value e tag (block-order b)))))
                        (and key (not (equal? value "")) (cons key value))))
                    entries))
      (let loop ((fields (append (convert (block-image b) main-tags)
                                 (convert (block-exposure b) main-tags)
                                 (convert (block-gps b) gps-tags)))
                 (acc '()))
        ;; the first one counts if a tag is there twice
        (cond ((null? fields) (reverse acc))
              ((assv (caar fields) acc) (loop (cdr fields) acc))
              (else (loop (cdr fields) (cons (car fields) acc))))))

    (define (read-exif-thumbnail image)
      "Syntax: (read-exif-thumbnail image)
Library: (image exif)
Description: The small preview that most cameras put into the EXIF data of
  image (a file name or bytevector, as for read-exif): a bytevector with a
  JPEG, or #f if there is none.
Example:
  (read-exif-thumbnail \"photo.jpg\") => #u8(255 216 255 ...)"
      (let ((b (call-with-source image image-block)))
        (and b (block-thumbnail b))))

    (define (exif-ref exif key . default)
      "Syntax: (exif-ref exif key [default])
Library: (image exif)
Description: The value of key in the EXIF data exif, as read-exif returns it,
  or default (without it, #f) if there is none.
Example:
  (exif-ref (read-exif \"photo.jpg\") 'f-number) => 14/5"
      (let ((field (assv key exif)))
        (cond (field (cdr field))
              ((pair? default) (car default))
              (else #f))))

    (define (digits-at? s i n)
      (and (<= (+ i n) (string-length s))
           (every char-numeric? (string->list (substring s i (+ i n))))))

    ;; "2024?05?01?12?30?00..." with any separators?
    (define (date-text? s)
      (and (>= (string-length s) 19)
           (digits-at? s 0 4)
           (every (lambda (i) (digits-at? s i 2)) '(5 8 11 14 17))))

    (define (exif-time exif . which)
      "Syntax: (exif-time exif [which])
Library: (image exif)
Description: When the photo was taken, as an ISO 8601 string, with fractions
  of a second and the offset from UTC if the camera noted them; without an
  offset it is the local time of the camera's clock. which is original (the
  exposure), digitized, or modified (the last change of the file); by default
  the first of them that is there. #f if there is no valid date.
Example:
  (exif-time (read-exif \"photo.jpg\")) => \"2024-05-01T12:30:00+02:00\""
      (define (time date fraction offset)
        (let ((s (exif-ref exif date)))
          (and (string? s)
               (date-text? s)
               (not (string=? (substring s 0 4) "0000"))
               (let ((f (exif-ref exif fraction))
                     (o (exif-ref exif offset)))
                 (string-append (substring s 0 4)
                                "-"
                                (substring s 5 7)
                                "-"
                                (substring s 8 10)
                                "T"
                                (substring s 11 13)
                                ":"
                                (substring s 14 16)
                                ":"
                                (substring s 17 19)
                                (if (and (string? f)
                                         (positive? (string-length f))
                                         (digits-at? f 0 (string-length f)))
                                    (string-append "." f)
                                    "")
                                (if (and (string? o)
                                         (= (string-length o) 6)
                                         (memv (string-ref o 0) '(#\+ #\-)))
                                    o
                                    ""))))))
      (define (get which)
        (case which
          ((original)
           (time 'date-time-original
                 'sub-sec-time-original
                 'offset-time-original))
          ((digitized)
           (time 'date-time-digitized
                 'sub-sec-time-digitized
                 'offset-time-digitized))
          ((modified) (time 'date-time 'sub-sec-time 'offset-time))
          (else (error "which must be original, digitized or modified"
                       which))))
      (if (pair? which)
          (get (car which))
          (or (get 'original) (get 'digitized) (get 'modified))))

    (define (exif-location exif)
      "Syntax: (exif-location exif)
Library: (image exif)
Description: Where the photo was taken: a list of the latitude and longitude
  in degrees (north and east positive) and, if known, the altitude in metres
  (negative below sea level). #f if there is no location.
Example:
  (exif-location (read-exif \"photo.jpg\")) => (47.3769 8.5417 408.0)"
      (define (finite-number? x) (and (real? x) (finite? x)))
      (define (degrees key)
        (let* ((v (exif-ref exif key))
               (parts (cond ((vector? v) (vector->list v))
                            ((number? v) (list v))
                            (else '()))))
          (and (pair? parts)
               (every finite-number? parts)
               (fold (lambda (x unit sum) (+ sum (/ x unit)))
                     0
                     parts
                     '(1 60 3600)))))
      (define (signed x key negative)
        (let ((ref (exif-ref exif key)))
          (inexact (if (and (string? ref) (string-prefix-ci? negative ref))
                       (- x)
                       x))))
      (let ((lat (degrees 'gps-latitude))
            (lon (degrees 'gps-longitude))
            (alt (exif-ref exif 'gps-altitude)))
        (and lat lon
             (<= lat 90)
             (<= lon 180)
             (cons* (signed lat 'gps-latitude-ref "S")
                    (signed lon 'gps-longitude-ref "W")
                    (if (finite-number? alt)
                        (list (inexact (if
                                        (eqv?
                                         (exif-ref exif 'gps-altitude-ref)
                                         1)
                                        (- alt)
                                        alt)))
                        '())))))

    ;; --- values as text ---------------------------------------------------------

    (define names
      '((orientation (1 . "normal")
                     (2 . "mirrored horizontally")
                     (3 . "rotated 180°")
                     (4 . "mirrored vertically")
                     (5 .
                      "mirrored horizontally, to be rotated 270° clockwise")
                     (6 . "to be rotated 90° clockwise")
                     (7 .
                      "mirrored horizontally, to be rotated 90° clockwise")
                     (8 . "to be rotated 270° clockwise"))
        (exposure-program (1 . "manual")
                          (2 . "program")
                          (3 . "aperture priority")
                          (4 . "shutter priority")
                          (5 . "creative")
                          (6 . "action")
                          (7 . "portrait")
                          (8 . "landscape"))
        (exposure-mode (0 . "auto") (1 . "manual") (2 . "auto bracket"))
        (metering-mode (1 . "average")
                       (2 . "center-weighted average")
                       (3 . "spot")
                       (4 . "multi-spot")
                       (5 . "pattern")
                       (6 . "partial")
                       (255 . "other"))
        (white-balance (0 . "auto") (1 . "manual"))
        (light-source (0 . "unknown")
                      (1 . "daylight")
                      (2 . "fluorescent")
                      (3 . "tungsten")
                      (4 . "flash")
                      (9 . "fine weather")
                      (10 . "cloudy")
                      (11 . "shade")
                      (12 . "daylight fluorescent")
                      (13 . "day white fluorescent")
                      (14 . "cool white fluorescent")
                      (15 . "white fluorescent")
                      (17 . "standard light A")
                      (18 . "standard light B")
                      (19 . "standard light C")
                      (20 . "D55")
                      (21 . "D65")
                      (22 . "D75")
                      (23 . "D50")
                      (24 . "studio tungsten")
                      (255 . "other"))
        (color-space (1 . "sRGB") (2 . "Adobe RGB") (65535 . "uncalibrated"))
        (resolution-unit (1 . "none") (2 . "inches") (3 . "cm"))
        (focal-plane-resolution-unit (1 . "none") (2 . "inches") (3 . "cm"))
        (scene-capture-type (0 . "standard")
                            (1 . "landscape")
                            (2 . "portrait")
                            (3 . "night"))
        (sensing-method (1 . "not defined")
                        (2 . "one-chip color area")
                        (3 . "two-chip color area")
                        (4 . "three-chip color area")
                        (5 . "color sequential area")
                        (7 . "trilinear")
                        (8 . "color sequential linear"))
        (gain-control (0 . "none")
                      (1 . "low gain up")
                      (2 . "high gain up")
                      (3 . "low gain down")
                      (4 . "high gain down"))
        (contrast (0 . "normal") (1 . "soft") (2 . "hard"))
        (saturation (0 . "normal") (1 . "low") (2 . "high"))
        (sharpness (0 . "normal") (1 . "soft") (2 . "hard"))
        (custom-rendered (0 . "normal") (1 . "custom"))
        (subject-distance-range (0 . "unknown")
                                (1 . "macro")
                                (2 . "close")
                                (3 . "distant"))
        (file-source (1 . "film scanner")
                     (2 . "reflection print scanner")
                     (3 . "digital camera"))
        (scene-type (1 . "directly photographed"))
        (gps-altitude-ref (0 . "above sea level") (1 . "below sea level"))))

    ;; a number with at most two decimals
    (define (number-text x)
      (cond ((not (and (real? x) (finite? x))) "unknown")
            ((< x 0) (string-append "-" (number-text (- x))))
            (else (let* ((n (exact (round (* 100 (exact x)))))
                         (whole (number->string (quotient n 100)))
                         (rest (remainder n 100)))
                    (cond ((= rest 0) whole)
                          ((= (remainder rest 10) 0)
                           (string-append
                            whole
                            "."
                            (number->string (quotient rest 10))))
                          (else (string-append whole
                                               (if (< rest 10) ".0" ".")
                                               (number->string rest))))))))

    (define (flash-text n)
      (let ((mode (modulo (quotient n 8) 4)))
        (string-append (cond ((odd? (quotient n 32)) "no flash")
                             ((odd? n) "fired")
                             (else "did not fire"))
                       (case mode
                         ((1) ", compulsory")
                         ((2) ", suppressed")
                         ((3) ", auto")
                         (else ""))
                       (if (odd? (quotient n 64)) ", red-eye reduction" "")
                       (case (modulo (quotient n 2) 4)
                         ((2) ", return light not detected")
                         ((3) ", return light detected")
                         (else "")))))

    (define (exif-format key value)
      "Syntax: (exif-format key value)
Library: (image exif)
Description: The value of the EXIF field key as text for people: the exposure
  time as a fraction, units, and the meaning of codes such as those of
  orientation, metering-mode or flash. Other numbers have at most two
  decimals, and bytes only their number.
Example:
  (exif-format 'exposure-time 1/125) => \"1/125 s\"
  (exif-format 'f-number 14/5)       => \"f/2.8\"
  (exif-format 'metering-mode 5)     => \"pattern\""
      (define (known? x) (and (real? x) (finite? x)))
      (cond ((string? value) value)
            ((bytevector? value)
             (string-append (number->string (bytevector-length value))
                            " bytes"))
            ((vector? value)
             (string-join (map number-text (vector->list value)) " "))
            ((not (known? value)) "unknown")
            ((assq key names)
             =>
             (lambda (row)
               (let ((name (assv value (cdr row))))
                 (if name (cdr name) (number-text value)))))
            (else (case key
                    ((exposure-time)
                     (string-append (if
                                     (and (> value 0) (< value 1/4))
                                     (string-append
                                      "1/"
                                      (number->string
                                       (exact (round (/ 1 (exact value))))))
                                     (number-text value))
                                    " s"))
                    ((f-number) (string-append "f/" (number-text value)))
                    ((focal-length focal-length-35mm)
                     (string-append (number-text value) " mm"))
                    ((exposure-bias)
                     (string-append (if (> value 0) "+" "")
                                    (number-text value)
                                    " EV"))
                    ((subject-distance gps-altitude gps-h-positioning-error)
                     (string-append (number-text value) " m"))
                    ((flash)
                     (if (exact-integer? value) (flash-text value) "unknown"))
                    (else (number-text value))))))

    ;; --- making entries -------------------------------------------------------

    (define (bad-value key value)
      (error (string-append "bad value for the EXIF field "
                            (symbol->string key))
             value))

    (define type-numbers
      '((byte . 1)
        (ascii . 2)
        (short . 3)
        (long . 4)
        (rational . 5)
        (undefined . 7)
        (srational . 10)))

    ;; numerator and denominator of the number nearest to x that fit
    (define (ratio-parts key x low high)
      (cond ((not (real? x)) (bad-value key x))
            ((nan? x) '(0 . 0))
            ((infinite? x) (if (or (> x 0) (= low 0)) '(1 . 0) '(-1 . 0)))
            (else (let loop ((r (exact x))
                             (scale 1000000))
                    (let ((n (numerator r))
                          (d (denominator r)))
                      (cond ((and (<= low n high)
                                  (<= d high)
                                  (or (exact? x) (<= d 1000000)))
                             (cons n d))
                            ((< scale 1) (bad-value key x))
                            (else (loop (/ (round (* (exact x) scale)) scale)
                                        (quotient scale 10)))))))))

    (define (numbers->bytes key values type order)
      (define (whole n high)
        (if (and (exact-integer? n) (<= 0 n high)) n (bad-value key n)))
      (bytes-concatenate (map (lambda (x)
                                (case type
                                  ((byte) (bytevector (whole x 255)))
                                  ((short) (u16-bytes (whole x 65535) order))
                                  ((long)
                                   (u32-bytes (whole x 4294967295) order))
                                  ((rational)
                                   (let ((r (ratio-parts key x 0 4294967295)))
                                     (bytevector-append
                                      (u32-bytes (car r) order)
                                      (u32-bytes (cdr r) order))))
                                  (else
                                   (let
                                       ((r
                                         (ratio-parts key x -2147483648
                                                      2147483647))
                                        (bv (make-bytevector 8 0)))
                                     (bytevector-s32-set! bv 0 (car r) order)
                                     (bytevector-s32-set! bv 4 (cdr r) order)
                                     bv))))
                              values)))

    (define (ascii? string)
      (every (lambda (c) (< (char->integer c) 128)) (string->list string)))

    (define (encode-comment string order)
      (if (ascii? string)
          (bytevector-append (string->utf8 "ASCII\x0;\x0;\x0;")
                             (string->utf8 string))
          (bytevector-append (string->utf8 "UNICODE\x0;")
                             (string->bytevector/charset
                              string
                              (if (eq? order 'big) "utf-16be" "utf-16le")))))

    ;; "2024-05-01T12:30:00" and the like -> "2024:05:01 12:30:00"
    (define (date-value key s)
      (unless (date-text? s) (bad-value key s))
      (string-append (substring s 0 4)
                     ":"
                     (substring s 5 7)
                     ":"
                     (substring s 8 10)
                     " "
                     (substring s 11 13)
                     ":"
                     (substring s 14 16)
                     ":"
                     (substring s 17 19)))

    (define (make-tag-entry tag value order)
      (let* ((key (tag-key tag))
             (type (tag-type tag))
             (text (lambda ()
                     (if (string? value) value (bad-value key value))))
             (data (case (or (tag-kind tag) type)
                     ((ascii)
                      (bytevector-append (string->utf8 (text))
                                         (bytevector 0)))
                     ((date)
                      (bytevector-append
                       (string->utf8 (date-value key (text)))
                       (bytevector 0)))
                     ((comment) (encode-comment (text) order))
                     ((utf16)
                      (bytevector-append
                       (string->bytevector/charset (text) "utf-16le")
                       (bytevector 0 0)))
                     ((version) (string->utf8 (text)))
                     ((code) (numbers->bytes key (list value) 'byte order))
                     ((undefined)
                      (if (bytevector? value) value (bad-value key value)))
                     (else (cond ((and (bytevector? value) (eq? type 'byte))
                                  value)
                                 ((vector? value)
                                  (numbers->bytes key
                                                  (vector->list value)
                                                  type
                                                  order))
                                 (else (numbers->bytes key
                                                       (list value)
                                                       type
                                                       order))))))
             (number (cdr (assq type type-numbers))))
        (when (= (bytevector-length data) 0) (bad-value key value))
        (make-entry (tag-id tag)
                    number
                    (quotient (bytevector-length data) (type-size number))
                    data
                    #f)))

    ;; --- changes ----------------------------------------------------------------

    (define (location-changes value)
      (define (part x limit keys refs)
        (unless (and (real? x) (<= (- limit) x limit))
          (error "bad value for the EXIF field gps" value))
        ;; seconds with four decimals, some millimetres
        (let* ((n (exact (round (* 36000000 (abs (exact x))))))
               (degrees (quotient n 36000000))
               (rest (- n (* degrees 36000000)))
               (minutes (quotient rest 600000)))
          (list (cons (car keys) (if (< x 0) (cdr refs) (car refs)))
                (cons (cdr keys)
                      (vector degrees minutes
                              (/ (- rest (* minutes 600000)) 10000))))))
      (let ((v (if (vector? value) (vector->list value) value)))
        (unless (and (list? v) (<= 2 (length v) 3))
          (error "the EXIF field gps needs (latitude longitude [altitude])"
                 value))
        (append (part (car v)
                      90
                      '(gps-latitude-ref . gps-latitude)
                      '("N" . "S"))
                (part (cadr v)
                      180
                      '(gps-longitude-ref . gps-longitude)
                      '("E" . "W"))
                (if (null? (cddr v))
                    '((gps-altitude-ref . #f) (gps-altitude . #f))
                    (let ((alt (caddr v)))
                      (unless (and (real? alt) (finite? alt))
                        (error "bad value for the EXIF field gps" value))
                      (list (cons 'gps-altitude-ref (if (< alt 0) 1 0))
                            (cons 'gps-altitude
                                  (/ (round (* 100 (abs (exact alt))))
                                     100))))))))

    (define (replace-entry entries e) (cons e (without entries (entry-id e))))

    ;; block with the field key set to value, or removed if value is #f
    (define (change-block b key value)
      (let ((order (block-order b)))
        (define (update image exposure gps)
          (make-block order image exposure gps
                      (block-interop b)
                      (block-thumbnail-ifd b)
                      (block-thumbnail b)))
        (cond ((eq? key 'gps)
               (if value
                   (fold (lambda (change b)
                           (change-block b (car change) (cdr change)))
                         b
                         (location-changes value))
                   (update (block-image b) (block-exposure b) '())))
              ((eq? key 'thumbnail)
               (unless (or (not value) (bytevector? value))
                 (bad-value key value))
               (make-block order
                           (block-image b)
                           (block-exposure b)
                           (block-gps b)
                           (block-interop b)
                           (cond ((not value) '())
                                 ((block-thumbnail b) (block-thumbnail-ifd b))
                                 ;; compression 6: a JPEG
                                 (else (list
                                        (make-tag-entry
                                         (assq 'compression image-tags)
                                         6
                                         order))))
                           value))
              ((and (eq? key 'maker-note) (not value))
               (update (block-image b)
                       (without (block-exposure b) maker-note)
                       (block-gps b)))
              ((assq key gps-tags)
               =>
               (lambda (tag)
                 (update (block-image b)
                         (block-exposure b)
                         (if value
                             (replace-entry (block-gps b)
                                            (make-tag-entry tag value order))
                             (without (block-gps b) (tag-id tag))))))
              ((assq key main-tags)
               =>
               (lambda (tag)
                 (let* ((image (without (block-image b) (tag-id tag)))
                        (exposure (without (block-exposure b) (tag-id tag)))
                        (e (and value (make-tag-entry tag value order)))
                        (here? (and (assq key image-tags) #t)))
                   (update (if (and e here?) (cons e image) image)
                           (if (and e (not here?)) (cons e exposure) exposure)
                           (block-gps b)))))
              (else (error "unknown EXIF field" key)))))

    (define empty-block (make-block 'little '() '() '() '() '() #f))

    (define (block-empty? b)
      (and (null? (block-image b))
           (null? (block-exposure b))
           (null? (block-gps b))
           (not (block-thumbnail b))))

    ;; the directories must name the version of EXIF they follow
    (define (add-versions b)
      (let* ((missing? (lambda (entries key tags)
                         (and (pair? entries)
                              (not (find-entry entries
                                               (tag-id (assq key tags)))))))
             (b (if (missing? (block-exposure b) 'exif-version exposure-tags)
                    (change-block b 'exif-version "0232")
                    b)))
        (if (missing? (block-gps b) 'gps-version-id gps-tags)
            (change-block b 'gps-version-id (bytevector 2 3 0 0))
            b)))

    ;; --- writing the block ------------------------------------------------------

    (define (block->bytes b)
      (define order (block-order b))
      (when (find-entry (block-image b) sub-ifds)
        (error "cannot change EXIF data with more images in it (SubIFDs)"))
      (let* ((note (find-entry (block-exposure b) maker-note))
             (note-start (and note (entry-offset note)))
             ;; the place of the maker's data, or none
             (fixed? (and note-start (>= note-start 8)))
             (fixed-start (if fixed? note-start 0))
             (fixed-end (if fixed?
                            (+ note-start
                               (bytevector-length (entry-data note)))
                            0))
             (before 8)
             (after (max 8 fixed-end))
             (chunks '()))

        ;; -> the offset of n new bytes, in front of the fixed ones if they
        ;; fit there; offsets are even
        (define (allocate! n)
          (let* ((even (lambda (x) (+ x (modulo x 2))))
                 (start (even before)))
            (if (and fixed? (<= (+ start n) fixed-start))
                (begin
                  (set! before (+ start n))
                  start)
                (let ((start (even after)))
                  (set! after (+ start n))
                  start))))

        (define (put! offset bv) (set! chunks (cons (cons offset bv) chunks)))

        (define (place! bv)
          (let ((offset (allocate! (bytevector-length bv))))
            (put! offset bv)
            offset))

        (define (table-size entries) (+ 6 (* 12 (length entries))))

        ;; writes the values of entries, then their table to offset
        (define (put-directory! offset entries next)
          (put! offset
                (bytes-concatenate (append
                                    (list (u16-bytes (length entries) order))
                                    (map
                                     (lambda (e)
                                       (let*
                                           ((data (entry-data e))
                                            (n (bytevector-length data)))
                                         (bytevector-append
                                          (u16-bytes (entry-id e) order)
                                          (u16-bytes (entry-type e) order)
                                          (u32-bytes (entry-count e) order)
                                          (cond
                                           ((<= n 4)
                                            (bytevector-append
                                             data
                                             (make-bytevector (- 4 n) 0)))
                                           ((and fixed? (eq? e note))
                                            (put! fixed-start data)
                                            (u32-bytes fixed-start order))
                                           (else
                                            (u32-bytes (place! data)
                                                       order))))))
                                     (sort-entries entries))
                                    (list (u32-bytes next order))))))

        (define (place-directory! entries)
          (let ((offset (allocate! (table-size entries))))
            (put-directory! offset entries 0)
            offset))

        (define (long id value)
          (make-entry id 4 1 (u32-bytes value order) #f))

        ;; an entry for the directory entries, if there is anything in it
        (define (pointer id entries)
          (if (null? entries)
              '()
              (list (long id (place-directory! entries)))))

        ;; readers expect IFD0 right after the header, so it gets its place
        ;; first
        (let* ((has-exposure? (or (pair? (block-exposure b))
                                  (pair? (block-interop b))))
               (size (+ (table-size (block-image b))
                        (if has-exposure? 12 0)
                        (if (pair? (block-gps b)) 12 0)))
               (start (allocate! size))
               (exposure (if has-exposure?
                             (pointer exif-pointer
                                      (append
                                       (block-exposure b)
                                       (pointer interop-pointer
                                                (block-interop b))))
                             '()))
               (gps (pointer gps-pointer (block-gps b)))
               (thumbnail (block-thumbnail b))
               ;; an uncompressed thumbnail (its data in strips) is left
               ;; out: it would need more than its directory
               (next (cond (thumbnail (place-directory!
                                       (append
                                        (block-thumbnail-ifd b)
                                        (list
                                         (long thumbnail-offset
                                               (place! thumbnail))
                                         (long
                                          thumbnail-length
                                          (bytevector-length thumbnail))))))
                           ((or (null? (block-thumbnail-ifd b))
                                (find-entry (block-thumbnail-ifd b)
                                            strip-offsets))
                            0)
                           (else (place-directory!
                                  (block-thumbnail-ifd b))))))
          (put-directory! start (append (block-image b) exposure gps) next)
          (let
              ((out (make-bytevector (fold
                                      (lambda (c end)
                                        (max
                                         end
                                         (+ (car c)
                                            (bytevector-length (cdr c)))))
                                      8
                                      chunks)
                                     0)))
            (bytevector-copy! out 0
                              (string->utf8 (if (eq? order 'big) "MM" "II")))
            (bytevector-u16-set! out 2 42 order)
            (bytevector-u32-set! out 4 start order)
            (for-each (lambda (c) (bytevector-copy! out (car c) (cdr c)))
                      chunks)
            out))))

    (define (sort-entries entries)
      (sort entries (lambda (a b) (< (entry-id a) (entry-id b)))))

    ;; --- writing files ------------------------------------------------------------

    (define (exif-segment data)
      (let ((size (+ 8 (bytevector-length data))))
        (when (> size 65535)
          (error
           "the EXIF data is too large for a JPEG (64 KB); the thumbnail or the maker-note could be removed"
           (bytevector-length data)))
        (bytevector-append (bytevector #xFF #xE1)
                           (u16-bytes size 'big)
                           (string->utf8 "Exif\x0;\x0;")
                           data)))

    (define (copy-part bv p) (bytevector-copy bv (part-start p) (part-end p)))

    ;; data: the new EXIF block, or #f for none
    (define (replace-in-jpeg bv data)
      (let* ((src (bytevector-source bv))
             (segments (jpeg-segments src))
             (rest (bytevector-copy bv
                                    (if (null? segments)
                                        2
                                        (part-end (last segments)))))
             (new (if data (list (exif-segment data)) '()))
             (old? (lambda (p) (exif-segment? src p)))
             (copy (lambda (ps) (map (lambda (p) (copy-part bv p)) ps)))
             ;; a new one follows the JFIF header, which must be the first
             (at (or (list-index old? segments)
                     (if (and (pair? segments)
                              (= (part-type (car segments)) #xE0))
                         1
                         0))))
        (bytes-concatenate (append (list (bytevector-copy bv 0 2))
                                   (copy (take segments at))
                                   new
                                   (copy (remove old? (drop segments at)))
                                   (list rest)))))

    (define crc-table
      (let ((table (make-vector 256 0)))
        (do ((n 0 (+ n 1))) ((= n 256) table)
          (vector-set! table n
                       (let loop ((c n) (k 0))
                         (cond ((= k 8) c)
                               ((odd? c)
                                (loop (bitwise-xor #xEDB88320 (quotient c 2))
                                      (+ k 1)))
                               (else (loop (quotient c 2) (+ k 1)))))))))

    (define (crc32 bv)
      (let ((n (bytevector-length bv)))
        (let loop ((i 0) (c #xFFFFFFFF))
          (if (= i n)
              (bitwise-xor c #xFFFFFFFF)
              (loop (+ i 1)
                    (bitwise-xor (vector-ref
                                  crc-table
                                  (bitwise-xor (remainder c 256) (u8 bv i)))
                                 (quotient c 256)))))))

    (define (png-chunk type data)
      (let ((body (bytevector-append (string->utf8 type) data)))
        (bytevector-append (u32-bytes (bytevector-length data) 'big)
                           body
                           (u32-bytes (crc32 body) 'big))))

    (define (replace-in-png bv data)
      (let* ((src (bytevector-source bv))
             (chunks (png-chunks src))
             (kept (remove (lambda (p) (string=? (part-type p) "eXIf"))
                           chunks))
             (at (or (list-index (lambda (p) (string=? (part-type p) "IDAT"))
                                 kept)
                     (error "a PNG without image data")))
             (copy (lambda (ps) (map (lambda (p) (copy-part bv p)) ps))))
        (bytes-concatenate (append (list (bytevector-copy bv 0 8))
                                   (copy (take kept at))
                                   (if data
                                       (list (png-chunk "eXIf" data))
                                       '())
                                   (copy (drop kept at))
                                   (list
                                    (bytevector-copy
                                     bv
                                     (part-end (last chunks))))))))

    (define (webp-chunk type data)
      (bytevector-append (string->latin1 type)
                         (u32-bytes (bytevector-length data) 'little)
                         data
                         (make-bytevector (modulo (bytevector-length data) 2)
                                          0)))

    ;; Width, height and transparency of the image chunk p, for the header
    ;; that a WebP needs as soon as it has metadata.
    (define (webp-size bv p)
      (let ((i (part-body p)))
        (cond ((string=? (part-type p) "VP8 ")
               (list (modulo (u16 bv (+ i 6) 'little) 16384)
                     (modulo (u16 bv (+ i 8) 'little) 16384)
                     #f))
              ((string=? (part-type p) "VP8L")
               (let ((bits (u32 bv (+ i 1) 'little)))
                 (list (+ 1 (modulo bits 16384))
                       (+ 1 (modulo (quotient bits 16384) 16384))
                       (odd? (quotient bits 268435456)))))
              (else (error "a WebP without image data")))))

    ;; The header chunk VP8X with its flags: animation 2, XMP 4, EXIF 8, alpha
    ;; 16, ICC 32. old: the header there was, or #f; first: the first chunk of
    ;; the picture.
    (define (webp-header bv old first exif? xmp? icc?)
      (define (flag set? n) (if set? n 0))
      (if old
          (let ((h (bytevector-copy bv (part-body old) (part-body-end old))))
            (bytevector-u8-set! h 0
                                (+ (bitwise-and (u8 h 0) 243)
                                   (flag xmp? 4)
                                   (flag exif? 8)))
            h)
          (let ((size (webp-size bv first))
                (h (make-bytevector 10 0)))
            ;; width and height less 1, 24 bits each
            (define (put! i n)
              (bytevector-u8-set! h i (modulo n 256))
              (bytevector-u8-set! h (+ i 1) (quotient n 256)))
            (bytevector-u8-set! h 0
                                (+ (flag exif? 8)
                                   (flag (caddr size) 16)
                                   (flag icc? 32)))
            (put! 4 (- (car size) 1))
            (put! 7 (- (cadr size) 1))
            h)))

    ;; the file of chunks (the parts to keep), with EXIF data if data is not #f
    (define (write-webp bv chunks data)
      (define (named? . types)
        (lambda (p) (and (member (part-type p) types) #t)))
      (define (copy ps)
        (map (lambda (p)
               (webp-chunk (part-type p)
                           (bytevector-copy bv
                                            (part-body p)
                                            (part-body-end p))))
             ps))
      (let* ((header (find-part chunks "VP8X"))
             (xmp (filter (named? "XMP ") chunks))
             (icc? (any (named? "ICCP") chunks))
             (rest (remove (named? "VP8X" "EXIF" "XMP ") chunks))
             (picture (find (named? "VP8 " "VP8L") rest)))
        (unless (or header picture) (error "a WebP without image data"))
        (let
            ((body (bytes-concatenate (append
                                       (list (string->utf8 "WEBP"))
                                       (if
                                        (or header data)
                                        (list
                                         (webp-chunk
                                          "VP8X"
                                          (webp-header bv header picture data
                                                       (pair? xmp)
                                                       icc?)))
                                        '())
                                       (copy rest)
                                       (if data
                                           (list (webp-chunk "EXIF" data))
                                           '())
                                       (copy xmp)))))
          (bytevector-append (string->utf8 "RIFF")
                             (u32-bytes (bytevector-length body) 'little)
                             body))))

    ;; the end of the last chunk of a WebP, as its header says
    (define (webp-end src)
      (min (source-size src) (+ 8 (u32 (read-at src 4 4) 0 'little))))

    ;; Raises an error if the parts of the file do not follow each other up to
    ;; the picture or the end. Such a file can be read as far as it goes, but
    ;; a change could make it worse.
    (define (check-intact src format)
      (define (after parts start)
        (if (null? parts) start (part-end (last parts))))
      (unless (case format
                ((jpeg)
                 (let loop ((pos (after (jpeg-segments src) 2)))
                   (let ((bv (read-at src pos 2)))
                     (and (= (bytevector-length bv) 2)
                          (= (u8 bv 0) #xFF)
                          (or (= (u8 bv 1) #xDA)
                              (and (= (u8 bv 1) #xFF) (loop (+ pos 1))))))))
                ((png)
                 (let ((chunks (png-chunks src)))
                   (and (pair? chunks)
                        (string=? (part-type (last chunks)) "IEND"))))
                (else (let ((chunks (webp-chunks src)))
                        (and (every (lambda (p)
                                      (or
                                       (not
                                        (member (part-type p)
                                                '("VP8X" "VP8 " "VP8L")))
                                       (>= (- (part-body-end p) (part-body p))
                                           10)))
                                    chunks)
                             (>= (after chunks 12) (webp-end src))))))
        (error "the image file is damaged" format)))

    (define (writable-format src)
      (let ((format (image-format src)))
        (case format
          ((jpeg png webp) (check-intact src format) format)
          ((tiff heif)
           (error "metadata can be read, but not changed, in this format"
                  format))
          (else (error "not an image with a known format")))))

    (define (update-exif image changes)
      "Syntax: (update-exif image changes)
Library: (image exif)
Description: A new image with other EXIF data. image is a bytevector with a
  JPEG, PNG or WebP. changes is an association list with only the fields to
  change, in the form of read-exif; #f removes a field. Dates may also be
  written as in ISO 8601, and inexact numbers are fine for fractions. Further
  fields: gps, a list of latitude, longitude and if wanted altitude, or #f
  for no location data at all; thumbnail, a small JPEG or #f; maker-note, only
  #f. Everything else in the file stays as it is, the picture and the maker's
  data as well. Raises an error for an unknown field or an unsuitable value,
  and if the data gets larger than a JPEG allows (64 KB).
Example:
  (update-exif jpeg '((artist . \"Ada\") (gps . (47.3769 8.5417))
                      (software . #f)))"
      (let* ((src (bytevector-source image))
             (format (writable-format src))
             (old (image-block src))
             (new (fold (lambda (change b)
                          (change-block b (car change) (cdr change)))
                        (or old empty-block)
                        changes)))
        (cond ((and (not old) (block-empty? new)) image)
              ((null? changes) image)
              (else (replace-block image format
                                   (and
                                    (not (block-empty? new))
                                    (block->bytes (add-versions new))))))))

    (define (replace-block image format data)
      (case format
        ((jpeg) (replace-in-jpeg image data))
        ((png) (replace-in-png image data))
        (else (let ((src (bytevector-source image)))
                (bytevector-append (write-webp image (webp-chunks src) data)
                                   ;; whatever follows the WebP
                                   (bytevector-copy image (webp-end src)))))))

    ;; --- removing everything --------------------------------------------------

    ;; The end of the picture in a JPEG: after the image data comes another
    ;; marker, and in the end EOI. pos: at the first SOS.
    (define (jpeg-end bv pos)
      (let ((n (bytevector-length bv)))
        (let loop ((i pos))
          (cond ((>= (+ i 1) n) n)
                ((not (= (u8 bv i) #xFF)) (loop (+ i 1)))
                (else (let ((m (u8 bv (+ i 1))))
                        (cond ((= m #xFF) (loop (+ i 1)))
                              ((or (= m 0) (<= #xD0 m #xD7)) (loop (+ i 2)))
                              ((= m #xD9) (+ i 2))
                              ((>= (+ i 3) n) n)
                              (else (loop
                                     (+ i 2 (u16 bv (+ i 2) 'big)))))))))))

    (define (strip-jpeg bv)
      (let* ((src (bytevector-source bv))
             (segments (jpeg-segments src))
             (start (if (null? segments) 2 (part-end (last segments))))
             (keep? (lambda (p)
                      (let ((m (part-type p)))
                        (cond ((= m #xE0) (segment-named? src p #xE0 "JFIF"))
                              ;; the color profile and Adobe's color transform
                              ((= m #xE2)
                               (segment-named? src p #xE2 "ICC_PROFILE"))
                              ((= m #xEE) (segment-named? src p #xEE "Adobe"))
                              (else (not
                                     (or (<= #xE0 m #xEF) (= m #xFE)))))))))
        (bytes-concatenate (append (list (bytevector-copy bv 0 2))
                                   (map (lambda (p) (copy-part bv p))
                                        (filter keep? segments))
                                   ;; phones add more pictures and videos
                                   (list
                                    (bytevector-copy bv start
                                                     (jpeg-end bv start)))))))

    (define png-picture-chunks
      '("IHDR" "PLTE" "IDAT" "IEND" "tRNS" "cHRM" "gAMA" "iCCP" "sBIT" "sRGB"
        "cICP" "mDCV" "cLLI" "bKGD" "hIST" "pHYs" "sPLT" "acTL" "fcTL"
        "fdAT"))

    (define (strip-png bv)
      (bytes-concatenate (cons (bytevector-copy bv 0 8)
                               (filter-map
                                (lambda (p)
                                  (and (member (part-type p)
                                               png-picture-chunks)
                                       (copy-part bv p)))
                                (png-chunks (bytevector-source bv))))))

    (define (strip-webp bv)
      (write-webp bv
                  (filter (lambda (p)
                            (member (part-type p)
                                    '("VP8X" "VP8 " "VP8L" "ALPH" "ANIM"
                                      "ANMF" "ICCP")))
                          (webp-chunks (bytevector-source bv)))
                  #f))

    (define (strip-metadata image)
      "Syntax: (strip-metadata image)
Library: (image exif)
Description: image, a bytevector with a JPEG, PNG or WebP, without its
  metadata: for publishing photos without the place, the time and the serial
  number of the camera. This removes EXIF, XMP, IPTC and comments, and what
  phones put after the picture (more pictures, videos). The picture itself and
  its color profile stay the same bytes. If the picture needs to be
  turned to be upright, a new EXIF block says only that.
Example:
  (strip-metadata jpeg)"
      (let* ((src (bytevector-source image))
             (format (writable-format src))
             (b (image-block src))
             (e (and b (find-entry (block-image b) 274)))
             (orientation (and e (entry-value e #f (block-order b))))
             (bare (case format
                     ((jpeg) (strip-jpeg image))
                     ((png) (strip-png image))
                     (else (strip-webp image)))))
        (if (and (exact-integer? orientation) (<= 2 orientation 8))
            (update-exif bare (list (cons 'orientation orientation)))
            bare)))

    ;; --- files ------------------------------------------------------------------

    (define (read-file file)
      (let
          ((bv (call-with-port (open-binary-input-file file)
                 (lambda (port)
                   (read-bytevector (max 1 (file-size file)) port)))))
        (if (eof-object? bv) (bytevector) bv)))

    ;; Writes to a new file first, so that a crash never leaves half an image.
    (define (write-file file bv)
      (let ((new (string-append file ".new~"))
            (mode (and (file-exists? file) (file-mode file))))
        (call-with-port (open-binary-output-file new)
          (lambda (port) (write-bytevector bv port)))
        (when mode (set-file-mode! new mode))
        (move-file new file)))

    (define (change-file file out change)
      (let* ((old (read-file file))
             (new (change old))
             (to (if (pair? out) (car out) file)))
        (unless (and (equal? to file) (equal? old new)) (write-file to new))))

    (define (update-exif! file changes . out)
      "Syntax: (update-exif! file changes [out-file])
Library: (image exif)
Description: Changes the EXIF data of the image file as update-exif does.
  With out-file, the result is written there and file stays as it is.
  The file is replaced in one step at the end, so an error leaves it
  unchanged.
Example:
  (update-exif! \"photo.jpg\" '((copyright . \"Ada\") (gps . #f)))"
      (change-file file out (lambda (bv) (update-exif bv changes))))

    (define (strip-metadata! file . out)
      "Syntax: (strip-metadata! file [out-file])
Library: (image exif)
Description: Removes the metadata of the image file as strip-metadata does.
  With out-file, the result is written there and file stays as it is.
Example:
  (strip-metadata! \"photo.jpg\" \"photo-web.jpg\")"
      (change-file file out strip-metadata))))
