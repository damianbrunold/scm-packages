;; Tests of (audio tags). The MP3 files are made here: frames of silence with
;; tags of every version in front; the other formats are tiny files in base64.
(import (scheme base)
        (scheme file)
        (scm charset)
        (scm compression)
        (scm crypto)
        (scm test)
        (audio tags))

(define (bytes . parts)
  (apply bytevector-append
         (map (lambda (p)
                (cond ((string? p) (string->utf8 p))
                      ((bytevector? p) p)
                      (else (bytevector p))))
              parts)))

(define (repeat n bv)
  (let loop ((n n) (acc '()))
    (if (= n 0) (apply bytevector-append acc) (loop (- n 1) (cons bv acc)))))

;; 100 frames of silence, 128 kbit/s, 44.1 kHz: 2.61 s
(define sound (repeat 100 (bytes #xFF #xFB #x90 0 (make-bytevector 413 0))))

(define (size4 n) (bytevector 0 0 (quotient n 256) (modulo n 256)))
(define (safe4 n) (bytevector 0 0 (quotient n 128) (modulo n 128)))

(define (utf-16 s)
  (bytes 1 #xFF #xFE (string->bytevector/charset s "utf-16le")))

;; a frame; size is size4 or safe4
(define (frame size id flags . parts)
  (let ((body (apply bytes parts)))
    (bytes id (size (bytevector-length body)) 0 flags body)))

(define (id3 version flags . frames)
  (let ((body (apply bytes frames)))
    (bytes "ID3" version 0 flags (safe4 (bytevector-length body)) body)))

(define jpeg (bytes #xFF #xD8 #xFF #xE0 "a cover" #xFF #xD9))
(define png (bytes #x89 "PNG" 13 10 26 10 "another"))

(define v22
  (bytes (id3 2 0
              (bytes "TT2" 0 0 5 0 "Halo")
              (bytes "TCO" 0 0 8 0 "(4)(51)")
              (bytes "TRK" 0 0 5 0 "3/12")
              (bytes "PIC" 0 0
                     (+ 6 (bytevector-length jpeg))
                     0
                     "JPG"
                     3
                     0
                     jpeg))
         sound))

(define v23
  (bytes (id3 3 0
              (frame size4 "TIT2" 0 (utf-16 "Größe ☃"))
              (frame size4 "TPE1" 0 0 "Ad" #xE4)
              (frame size4 "TCON" 0 0 "(17)Rock")
              (frame size4 "TYER" 0 0 "2024")
              (frame size4 "TDAT" 0 0 "0105")
              (frame size4 "TIME" 0 0 "1230")
              (frame size4 "COMM" 0 0 "engiTunNORM" 0 "000")
              (frame size4 "COMM" 0 0 "eng" 0 "for people")
              (frame size4 "TXXX" 0 0 "My Key" 0 "v1")
              (frame size4 "PRIV" 0 "own" 0 1 2 3)
              (frame size4 "APIC" 0 0 "image/jpeg" 0 3 "front" 0 jpeg)
              (make-bytevector 30 0))
         sound))

(define v24
  (bytes (id3 4 0
              (frame safe4 "TIT2" 0 3 "Größe 𝄞")
              (frame safe4 "TPE1" 0 3 "Ada" 0 "Grace")
              (frame safe4 "TDRC" 0 0 "2024-05-01")
              (frame safe4 "TRCK" 0 0 "3/12")
              (frame safe4 "TCMP" 0 0 "1")
              ;; compressed, with the length
              (let ((z (zlib-compress (bytes 0 "Zipped"))))
                (frame safe4 "TALB" 9 (safe4 7) z))
              ;; unsynchronised: FF 00 E0 for FF E0
              (frame safe4 "TCOM" 2 0 #xFF 0 #xE0))
         sound))

(define v1
  (bytes sound "TAG" "Title"
         (make-bytevector 25 0)
         "Artist"
         (make-bytevector 24 32)
         (make-bytevector 30 0)
         "1998"
         (make-bytevector 28 0)
         0
         7
         17))

(define flac
  (base64-decode (string-append
                  "ZkxhQwAAACICQAJAAAALAAANAfQA8AAABkCfCt/b50DLnNgYijV2HiR2BAAASAYAAABm"
                  "Zm1wZWcEAAAACgAAAHRpdGxlPUhhbG8KAAAAQVJUSVNUPUFkYQwAAABBUlRJU1Q9R3Jh"
                  "Y2UKAAAATGFiZWw9QWNtZYEAAGQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
                  "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
                  "AAAAAAAAAAAAAAAAAAAAAAAA//gkCADKAAAAznb/+CQIAc0AAACiDv/4dAgCAb9iAAAA"
                  "D+E=")))
(define m4a
  (base64-decode (string-append
                  "AAAAHGZ0eXBNNEEgAAACAE00QSBpc29taXNvMgAAA3ttb292AAAAbG12aGQAAAAAAAAA"
                  "AAAAAAAAAAPoAAAAyAABAAABAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAEAAAAA"
                  "AAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAACJXRyYWsA"
                  "AABcdGtoZAAAAAMAAAAAAAAAAAAAAAEAAAAAAAAAyAAAAAAAAAAAAAAAAQEAAAAAAQAA"
                  "AAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAAAAACRlZHRzAAAA"
                  "HGVsc3QAAAAAAAAAAQAAAMgAAAQAAAEAAAAAAZ1tZGlhAAAAIG1kaGQAAAAAAAAAAAAA"
                  "AAAAAB9AAAAKQFXEAAAAAAAtaGRscgAAAAAAAAAAc291bgAAAAAAAAAAAAAAAFNvdW5k"
                  "SGFuZGxlcgAAAAFIbWluZgAAABBzbWhkAAAAAAAAAAAAAAAkZGluZgAAABxkcmVmAAAA"
                  "AAAAAAEAAAAMdXJsIAAAAAEAAAEMc3RibAAAAGpzdHNkAAAAAAAAAAEAAABabXA0YQAA"
                  "AAAAAAABAAAAAAAAAAAAAQAQAAAAAB9AAAAAAAA2ZXNkcwAAAAADgICAJQABAASAgIAX"
                  "QBUAAAAAAB9AAAABJAWAgIAFFYhW5QAGgICAAQIAAAAgc3R0cwAAAAAAAAACAAAAAgAA"
                  "BAAAAAABAAACQAAAABxzdHNjAAAAAAAAAAEAAAABAAAAAwAAAAEAAAAUc3RzegAAAAAA"
                  "AAAEAAAAAwAAABRzdGNvAAAAAAAAAAEAAAOnAAAAGnNncGQBAAAAcm9sbAAAAAIAAAAB"
                  "//8AAAAcc2JncAAAAAByb2xsAAAAAQAAAAMAAAABAAAA4nVkdGEAAADabWV0YQAAAAAA"
                  "AAAhaGRscgAAAAAAAAAAbWRpcmFwcGwAAAAAAAAAAAAAAAClaWxzdAAAABypbmFtAAAA"
                  "FGRhdGEAAAABAAAAAEhhbG8AAAAgdHJrbgAAABhkYXRhAAAAAAAAAAAAAAADAAwAAAAA"
                  "ABljcGlsAAAAEWRhdGEAAAAVAAAAAAEAAABILS0tLQAAABxtZWFuAAAAAGNvbS5hcHBs"
                  "ZS5pVHVuZXMAAAASbmFtZQAAAABNeSBLZXkAAAASZGF0YQAAAAEAAAAAdjEAAAAIZnJl"
                  "ZQAAAAhmcmVlAAAAFG1kYXQBGCAHARggBwEYIAc=")))
(define opus
  (base64-decode (string-append
                  "T2dnUwACAAAAAAAAAAAAAAAAAAAAAGS5xGoBE09wdXNIZWFkAQE4AUAfAAAAAABPZ2dT"
                  "AAAAAAAAAAAAAAAAAAABAAAA838BkAFQT3B1c1RhZ3MGAAAAZmZtcGVnAwAAABQAAABl"
                  "bmNvZGVyPUxhdmMgbGlib3B1cwoAAAB0aXRsZT1IYWxvEAAAAHRyYWNrbnVtYmVyPTMv"
                  "MTJPZ2dTAAS4JgAAAAAAAAAAAAACAAAA5jAfeAsHBgYGBgYGBgYGBggL5jsjq2AICKyz"
                  "DsYICKyzDsYICKyzDsYICKyzDsYICKyzDsYICKyzDsYICKyzDsYICKyzDsYICKyzDsYI"
                  "CKyzDsY=")))

(define (ref audio key) (audio-tag-ref (read-audio-tags audio) key))
(define (refs audio key) (audio-tag-values (read-audio-tags audio) key))
(define (message thunk)
  (guard (e (else (error-object-message e)))
    (thunk)
    "no error"))

(test-runner-factory scm-test-runner)
(test-begin "audio tags")

(test-group "MP3"
  (test-equal '() (read-audio-tags sound))
  (test-equal '((title . "Halo")
                (genre . "Disco")
                (genre . "Techno-Industrial")
                (track . 3)
                (track-total . 12))
              (read-audio-tags v22))
  (test-equal '((title . "Größe ☃")
                (artist . "Adä")
                (genre . "Rock")
                (date . "2024-05-01T12:30")
                (comment . "for people")
                ("My Key" . "v1"))
              (read-audio-tags v23))
  (test-equal '((title . "Größe 𝄞")
                (artist . "Ada")
                (artist . "Grace")
                (album . "Zipped")
                (composer . "ÿà")
                (date . "2024-05-01")
                (track . 3)
                (track-total . 12)
                (compilation . #t))
              (read-audio-tags v24))
  (test-equal '((title . "Title")
                (artist . "Artist")
                (genre . "Rock")
                (date . "1998")
                (track . 7))
              (read-audio-tags v1)))

(test-group "other formats"
  (test-equal "Halo" (ref flac 'title))
  (test-equal '("Ada" "Grace") (refs flac 'artist))
  (test-equal "Acme" (ref flac 'publisher))
  (test-equal "Halo" (ref m4a 'title))
  (test-equal 3 (ref m4a 'track))
  (test-equal 12 (ref m4a 'track-total))
  (test-equal #t (ref m4a 'compilation))
  (test-equal "v1" (ref m4a "my key"))
  (test-equal "Halo" (ref opus 'title))
  (test-equal 3 (ref opus 'track))
  (test-error (read-audio-tags (string->utf8 "this is not a music file"))))

(test-group "properties"
  (define (all audio)
    (let ((p (read-audio-properties audio)))
      (map (lambda (k) (cdr (assq k p))) '(format sample-rate channels))))
  (define (seconds audio)
    (cdr (assq 'duration (read-audio-properties audio))))
  (test-equal '(mp3 44100 2) (all v23))
  (test-equal 128000 (cdr (assq 'bitrate (read-audio-properties v23))))
  (test-assert (< 2.6 (seconds v23) 2.62))
  (test-assert (< 2.6 (seconds v1) 2.62))
  (test-equal '(flac 8000 1) (all flac))
  (test-assert (< 0.19 (seconds flac) 0.21))
  (test-equal '(aac 8000 1) (all m4a))
  (test-equal 'opus (car (all opus)))
  (test-assert (< 0.15 (seconds opus) 0.25)))

(test-group "pictures"
  (let ((p (car (read-audio-pictures v23))))
    (test-equal 'front-cover (picture-type p))
    (test-equal "image/jpeg" (picture-mime-type p))
    (test-equal "front" (picture-description p))
    (test-equal jpeg (picture-data p)))
  (test-equal jpeg (picture-data (car (read-audio-pictures v22))))
  (test-equal '() (read-audio-pictures flac))
  (test-error (make-picture (string->utf8 "not a picture")))
  (test-error (make-picture jpeg 'no-such-type)))

(define changes
  `((title . "Neu ☃ 𝄞")
    (artist "Eva" "Zoë")
    (track . 5)
    (disc . 1)
    (disc-total . 2)
    (genre . "Jazz")
    (date . "2025-02-03")
    (comment . "Kömmentar")
    (lyrics . "a\nb")
    (bpm . 99)
    (compilation . #t)
    (isrc . "X1")
    (album . #f)
    ("Own" . "ö")
    (pictures ,(make-picture png) ,(make-picture jpeg 'back-cover "Rück"))))

(define (check-changed audio)
  (define (same key value) (test-equal value (refs audio key)))
  (same 'title '("Neu ☃ 𝄞"))
  (same 'artist '("Eva" "Zoë"))
  (same 'track '(5))
  (same 'disc '(1))
  (same 'disc-total '(2))
  (same 'genre '("Jazz"))
  (same 'date '("2025-02-03"))
  (same 'comment '("Kömmentar"))
  (same 'lyrics '("a\nb"))
  (same 'bpm '(99))
  (same 'compilation '(#t))
  (same 'isrc '("X1"))
  (same 'album '())
  (same "own" '("ö"))
  (test-equal (list png jpeg) (map picture-data (read-audio-pictures audio))))

(define (tail bv n) (bytevector-copy bv (- (bytevector-length bv) n)))

(test-group "changing"
  (for-each (lambda (audio)
              (let ((new (update-audio-tags audio changes)))
                (check-changed new)
                (check-changed (update-audio-tags new
                                                  '((title . "Neu ☃ 𝄞"))))
                ;; everything removed again
                (test-equal '()
                            (refs (update-audio-tags new '((title . #f)))
                                  'title))
                (test-equal '()
                            (read-audio-pictures
                             (update-audio-tags new '((pictures . #f)))))))
            (list sound v22 v23 v24 v1 flac m4a))
  ;; the sound stays the same
  (for-each (lambda (audio)
              (test-equal sound
                          (tail (update-audio-tags audio changes)
                                (bytevector-length sound))))
            (list sound v22 v23 v24))
  (test-equal (tail flac 20) (tail (update-audio-tags flac changes) 20))
  (test-equal v23 (update-audio-tags v23 '())))

(test-group "what is kept"
  (let ((new (update-audio-tags v23 '((title . "Neu")))))
    ;; it fits into the space of the old tag
    (test-equal (bytevector-length v23) (bytevector-length new))
    (test-equal 3 (bytevector-u8-ref new 3))
    (test-equal "2024-05-01T12:30" (ref new 'date))
    (test-equal "v1" (ref new "My Key")))
  ;; the other half of a pair
  (test-equal 12 (ref (update-audio-tags v24 '((track . 4))) 'track-total))
  (test-equal 3 (ref (update-audio-tags m4a '((track-total . 9))) 'track))
  (test-equal 3 (ref (update-audio-tags m4a '((track-total . #f))) 'track))
  ;; ID3v1 is adapted, and the new ID3v2 tag has what it had
  (let ((new (update-audio-tags v1 '((title . "Neu")))))
    (test-equal "Artist" (ref new 'artist))
    (test-equal (bytes "TAG" "Neu" 0) (bytevector-copy (tail new 128) 0 7))
    (test-equal (bytes "Artist" 0) (bytevector-copy (tail new 128) 33 40))))

;; the positions of the sound in an M4A must follow it: the bytes there stay
(define (find-bytes bv text)
  (let* ((part (string->utf8 text))
         (n (bytevector-length part)))
    (let loop ((i 0))
      (if (equal? (bytevector-copy bv i (+ i n)) part) i (loop (+ i 1))))))

(define (first-chunk bv)
  (let* ((i (+ 12 (find-bytes bv "stco")))
         (pos (+ (* 65536 (bytevector-u8-ref bv (+ i 1)))
                 (* 256 (bytevector-u8-ref bv (+ i 2)))
                 (bytevector-u8-ref bv (+ i 3)))))
    (bytevector-copy bv pos (+ pos 8))))

(test-group "M4A positions"
  (let ((new (update-audio-tags m4a changes)))
    (test-assert (> (bytevector-length new) (bytevector-length m4a)))
    (test-equal (first-chunk m4a) (first-chunk new))))

(test-group "errors"
  (test-error (update-audio-tags v23 '((no-such-tag . "x"))))
  (test-error (update-audio-tags v23 '((track . "three"))))
  (test-error (update-audio-tags v23 '((track . -1))))
  (test-error (update-audio-tags v23 '((title . 5))))
  (test-error (update-audio-tags v23 '((pictures . "cover.jpg"))))
  (test-equal "tags can be read, but not changed, in this format"
              (message (lambda () (update-audio-tags opus '((title . "x"))))))
  (for-each (lambda (audio)
              (do ((n 0 (+ n 7)))
                  ((>= n (min 1500 (bytevector-length audio))))
                (guard (e ((error-object? e) #t))
                  (read-audio-tags (bytevector-copy audio 0 n))
                  (read-audio-properties (bytevector-copy audio 0 n)))))
            (list v22 v23 v24 flac m4a opus))
  (test-assert #t))

(define (write-bytes file bv)
  (call-with-port (open-binary-output-file file)
    (lambda (p) (write-bytevector bv p))))

(define file "test-audio-tags.tmp.mp3")
(define copy "test-audio-tags.tmp2.mp3")

(test-group "files"
  (write-bytes file v23)
  (update-audio-tags! file '((title . "Copy")) copy)
  (test-equal "Größe ☃" (ref file 'title))
  (test-equal "Copy" (ref copy 'title))
  (update-audio-tags! file '((title . "Changed")))
  (test-equal "Changed" (ref file 'title))
  (test-equal 'mp3 (cdr (assq 'format (read-audio-properties file))))
  (delete-file file)
  (delete-file copy))

(test-end "audio tags")
