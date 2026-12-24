;; Copies photos to a folder, with the date and time they were taken as their
;; names. The photos themselves stay as they are.
;;
;;   scm photos-by-date.scm folder photo.jpg ...
(import (scheme base)
        (scheme file)
        (scheme process-context)
        (scheme write)
        (srfi 13)
        (scm fs)
        (image exif))

;; "2024-05-01T12:30:00" -> "2024-05-01_12-30-00"
(define (time->name time)
  (string-map (lambda (c)
                (case c
                  ((#\T) #\_)
                  ((#\:) #\-)
                  (else c)))
              (substring time 0 (min 19 (string-length time)))))

(define (extension file)
  (let ((dot (string-index-right file #\.)))
    (if dot (string-downcase (string-drop file dot)) "")))

;; the first name that is still free: photos may be of the same second
(define (free-name folder name ending)
  (let loop ((n 1))
    (let
        ((file (string-append folder "/" name
                              (if (= n 1)
                                  ""
                                  (string-append "-" (number->string n)))
                              ending)))
      (if (file-exists? file) (loop (+ n 1)) file))))

(define (copy-photo folder file)
  (let ((time (exif-time (read-exif file))))
    (display file)
    (display ": ")
    (if time
        (let ((new (free-name folder (time->name time) (extension file))))
          (copy-file file new)
          (display new))
        (display "no date, not copied"))
    (newline)))

(define arguments (cdr (command-line)))

(if (or (null? arguments) (null? (cdr arguments)))
    (display "usage: scm photos-by-date.scm folder photo.jpg ...\n")
    (for-each (lambda (file) (copy-photo (car arguments) file))
              (cdr arguments)))
