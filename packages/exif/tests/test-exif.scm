;; Tests of (image exif). The JPEG and PNG are made here, so that every byte of
;; their EXIF data is known; the other formats are tiny files in base64.
(import (scheme base)
        (scheme file)
        (scm bytevector)
        (scm crypto)
        (scm image)
        (scm test)
        (image exif))

(define (contains? bv part)
  (let ((n (bytevector-length part)))
    (let loop ((i 0))
      (cond ((> (+ i n) (bytevector-length bv)) #f)
            ((equal? (bytevector-copy bv i (+ i n)) part) #t)
            (else (loop (+ i 1)))))))

(define (u16 n order)
  (let ((bv (make-bytevector 2)))
    (bytevector-u16-set! bv 0 n order)
    bv))
(define (u32 n order)
  (let ((bv (make-bytevector 4)))
    (bytevector-u32-set! bv 0 n order)
    bv))

;; an EXIF block with Make, Orientation, an unknown tag, and an EXIF directory
;; with FNumber and a MakerNote that starts at offset 100
(define maker-note (string->utf8 "NOTE at a fixed place, 100"))
(define (block order)
  (define (w n) (u16 n order))
  (define (l n) (u32 n order))
  (let* ((head (bytevector-append (string->utf8
                                   (if (eq? order 'big) "MM" "II"))
                                  (w 42)
                                  (l 8)
                                  (w 4)
                                  (w #x010F)
                                  (w 2)
                                  (l 5)
                                  (l 92) ; Make: "Acme"
                                  (w #x0112)
                                  (w 3)
                                  (l 1)
                                  (w 6)
                                  (w 0) ; Orientation
                                  (w #x8769)
                                  (w 4)
                                  (l 1)
                                  (l 62) ; EXIF directory
                                  (w #xC123)
                                  (w 3)
                                  (l 1)
                                  (w 77)
                                  (w 0) ; unknown
                                  (l 0)))
         (exif (bytevector-append (w 2)
                                  (w #x829D)
                                  (w 5)
                                  (l 1)
                                  (l 126) ; FNumber
                                  (w #x927C)
                                  (w 7)
                                  (l 26)
                                  (l 100)))) ; MakerNote
    (bytevector-append head exif
                       (make-bytevector (- 92 (bytevector-length head) 26) 0)
                       (string->utf8 "Acme")
                       (bytevector 0 0 0 0)
                       maker-note
                       (l 28)
                       (l 10))))

(define pixels (make-image 8 6))
(define plain-jpeg (image->jpeg pixels))

(define (jpeg-with block)
  (bytevector-append (bytevector #xFF #xD8 #xFF #xE1)
                     (u16 (+ 8 (bytevector-length block)) 'big)
                     (string->utf8 "Exif")
                     (bytevector 0 0)
                     block
                     (bytevector-copy plain-jpeg 2)))

(define plain-png (image->png pixels))
(define webp
  (base64-decode (string-append
                  "UklGRjwAAABXRUJQVlA4IDAAAADQAQCdASoIAAgAAgA0JaACdLoB+AADsAD+8MQL/yC5"
                  "YXXI1/8gP+QH/ID/+PIAAAA=")))
(define avif
  (base64-decode (string-append
                  "AAAAHGZ0eXBhdmlmAAAAAG1pZjFhdmlmbWlhZgAAARdtZXRhAAAAAAAAACFoZGxyAAAA"
                  "AAAAAABwaWN0AAAAAAAAAAAAAAAAAAAAADRpbG9jAAAAAERAAAIAAQAAAAABOwABAAAA"
                  "AAAAAB8AAgAAAAABWgABAAAAAAAAATIAAAA4aWluZgAAAAAAAgAAABVpbmZlAgAAAAAB"
                  "AABhdjAxAAAAABVpbmZlAgAAAQACAABFeGlmAAAAAA5waXRtAAAAAAABAAAAVmlwcnAA"
                  "AAA4aXBjbwAAAAxhdjFDgQAMAAAAABRpc3BlAAAAAAAAAAgAAAAIAAAAEHBpeGkAAAAA"
                  "AwgICAAAABZpcG1hAAAAAAAAAAEAAQOBAgMAAAAaaXJlZgAAAAAAAAAOY2RzYwACAAEA"
                  "AQAAAVltZGF0EgAKCBgIv2CAhoNCMhEYAAooooQAALATVl9ApOsM/AAAAAZFeGlmAABN"
                  "TQAqAAAACAAHAQ8AAgAAAAUAAABiARoABQAAAAEAAABoARsABQAAAAEAAABwASgAAwAA"
                  "AAEAAQAAAhMAAwAAAAEAAQAAh2kABAAAAAEAAAB4iCUABAAAAAEAAAC2AAAAAEFjbWUA"
                  "AAAAAAEAAAABAAAAAQAAAAEABIKdAAUAAAABAAAArpAAAAcAAAAEMDIzMpEBAAcAAAAE"
                  "AQIDAKABAAMAAAAB//8AAAAAAAAAAAAOAAAABQAFAAAAAQAAAAQCAwAAAAEAAgAAAAJO"
                  "AAAAAAIABQAAAAMAAAD4AAMAAgAAAAJFAAAAAAQABQAAAAMAAAEQAAAAAAAAAC8AAAAB"
                  "AAAAHgAAAAEAAAAAAAAAAQAAAAgAAAABAAAAHgAAAAEAAAAAAAAAAQ==")))

(define (message thunk)
  (guard (e (else (error-object-message e)))
    (thunk)
    "no error"))

(test-runner-factory scm-test-runner)
(test-begin "image exif")

(test-group "reading"
  (for-each (lambda (order)
              (let ((e (read-exif (jpeg-with (block order)))))
                (test-equal "Acme" (exif-ref e 'make))
                (test-equal 6 (exif-ref e 'orientation))
                (test-equal 14/5 (exif-ref e 'f-number))
                (test-equal 'none (exif-ref e 'artist 'none))
                (test-equal #f (exif-ref e 'artist))
                (test-equal #f (exif-location e))
                (test-equal #f (exif-time e))
                (test-equal #f (exif-ref e #xC123))
                (let ((all (read-exif (jpeg-with (block order)) 'all)))
                  (test-equal 77 (exif-ref all #xC123))
                  (test-equal maker-note (exif-ref all 'maker-note)))))
            '(big little))
  (test-equal '() (read-exif plain-jpeg))
  (test-equal '() (read-exif plain-png))
  (test-equal "Acme" (exif-ref (read-exif avif) 'make))
  (test-equal 14/5 (exif-ref (read-exif avif) 'f-number))
  (test-equal #f (read-exif-thumbnail plain-jpeg))
  (test-error (read-exif (string->utf8 "no image, just a text"))))

(define changes
  '((artist . "Ada Löwe")
    (exposure-time . 1/60)
    (exposure-bias . -2/3)
    (iso . 800)
    (date-time-original . "2025-01-02T03:04:05")
    (user-comment . "Grüsse ☃")
    (xp-title . "Tïtle")
    (gps . (-33.8688 151.2093 -12.5))
    (make . #f)))

(define (near? a b) (< (abs (- a b)) 1/100000))

(define (check-changed image)
  (let* ((e (read-exif image))
         (place (exif-location e)))
    (test-equal "Ada Löwe" (exif-ref e 'artist))
    (test-equal 1/60 (exif-ref e 'exposure-time))
    (test-equal -2/3 (exif-ref e 'exposure-bias))
    (test-equal 800 (exif-ref e 'iso))
    (test-equal "Grüsse ☃" (exif-ref e 'user-comment))
    (test-equal "Tïtle" (exif-ref e 'xp-title))
    (test-equal #f (exif-ref e 'make))
    (test-equal "2025-01-02T03:04:05" (exif-time e))
    (test-assert (near? -33.8688 (car place)))
    (test-assert (near? 151.2093 (cadr place)))
    (test-assert (near? -12.5 (car (cddr place))))))

(test-group "changing"
  (for-each (lambda (image) (check-changed (update-exif image changes)))
            (list plain-jpeg plain-png webp
                  (jpeg-with (block 'big))
                  (jpeg-with (block 'little))))
  ;; the picture stays the same
  (test-equal (image-pixels (image-decode plain-png))
              (image-pixels (image-decode (update-exif plain-png changes))))
  (test-equal (image-pixels (image-decode plain-jpeg))
              (image-pixels (image-decode (update-exif plain-jpeg changes))))
  ;; back to nothing
  (let
      ((e (read-exif (update-exif (update-exif plain-png '((artist . "Ada")))
                                  '((artist . #f))))))
    (test-equal #f (exif-ref e 'artist)))
  (test-equal plain-png (update-exif plain-png '())))

(test-group "what is kept, and what is not"
  (for-each (lambda (order)
              (let* ((old (jpeg-with (block order)))
                     (new (update-exif old changes))
                     (e (read-exif new 'all)))
                (test-equal 77 (exif-ref e #xC123))
                (test-equal 14/5 (exif-ref e 'f-number))
                ;; the MakerNote has offsets of its own, so it must not move
                (test-equal maker-note (exif-ref e 'maker-note))
                (test-equal maker-note
                            (bytevector-copy new (+ 12 100) (+ 12 126)))
                ;; a removed text is really gone
                (test-assert (contains? old (string->utf8 "Acme")))
                (test-assert (not (contains? new (string->utf8 "Acme"))))
                (test-equal #f
                            (exif-ref (read-exif
                                       (update-exif old '((maker-note . #f)))
                                       'all)
                                      'maker-note))))
            '(big little)))

(test-group "thumbnail"
  (let ((with (update-exif plain-jpeg `((thumbnail . ,plain-jpeg)))))
    (test-equal plain-jpeg (read-exif-thumbnail with))
    (test-equal plain-jpeg
                (read-exif-thumbnail (update-exif with '((artist . "Ada")))))
    (test-equal #f
                (read-exif-thumbnail (update-exif with
                                                  '((thumbnail . #f)))))))

(test-group "strip-metadata"
  (let* ((comment (bytevector-append (bytevector #xFF #xFE 0 8)
                                     (string->utf8 "secret")))
         (jpeg (jpeg-with (block 'big)))
         (jpeg (bytevector-append (bytevector-copy jpeg 0 2)
                                  comment
                                  (bytevector-copy jpeg 2)
                                  (string->utf8 "trailer")))
         (new (strip-metadata jpeg)))
    ;; how to turn the picture is all that stays
    (test-equal '((orientation . 6)) (read-exif new))
    (for-each (lambda (s)
                (test-assert (not (contains? new (string->utf8 s)))))
              '("Acme" "NOTE" "secret" "trailer"))
    (test-equal (image-pixels (image-decode plain-jpeg))
                (image-pixels (image-decode new))))
  (for-each (lambda (image)
              (test-equal '()
                          (read-exif (strip-metadata
                                      (update-exif image changes)))))
            (list plain-jpeg plain-png webp)))

(test-group "text"
  (test-equal "1/60 s" (exif-format 'exposure-time 1/60))
  (test-equal "f/2.8" (exif-format 'f-number 14/5))
  (test-equal "50 mm" (exif-format 'focal-length 50)))

(test-group "errors"
  (test-error (update-exif plain-jpeg '((no-such-field . 1))))
  (test-error (update-exif plain-jpeg '((iso . "many"))))
  (test-error (update-exif plain-jpeg '((gps . (100 200)))))
  (test-equal "metadata can be read, but not changed, in this format"
              (message (lambda () (update-exif avif '((artist . "Ada"))))))
  (test-equal "the image file is damaged"
              (message (lambda ()
                         (update-exif (bytevector-copy plain-jpeg 0 100)
                                      '((artist . "Ada"))))))
  ;; every beginning of a file can be read, or is refused with a message
  (let ((image (jpeg-with (block 'little))))
    (do ((n 0 (+ n 1))) ((= n 300))
      (guard (e ((error-object? e) #t))
        (read-exif (bytevector-copy image 0 n) 'all)))
    (test-assert #t)))

(define (write-bytes file bv)
  (call-with-port (open-binary-output-file file)
    (lambda (p) (write-bytevector bv p))))

(define file "test-exif.tmp.jpg")
(define copy "test-exif.tmp2.jpg")

(test-group "files"
  (write-bytes file (jpeg-with (block 'big)))
  (update-exif! file '((artist . "Ada")) copy)
  (test-equal #f (exif-ref (read-exif file) 'artist))
  (test-equal "Ada" (exif-ref (read-exif copy) 'artist))
  (update-exif! file '((artist . "Eva")))
  (test-equal "Eva" (exif-ref (read-exif file) 'artist))
  (strip-metadata! file)
  (test-equal '((orientation . 6)) (read-exif file))
  (delete-file file)
  (delete-file copy))

(test-end "image exif")
