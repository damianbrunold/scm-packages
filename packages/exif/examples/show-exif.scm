;; Shows the EXIF data of photos.
;;
;;   scm show-exif.scm photo.jpg ...
(import (scheme base)
        (scheme process-context)
        (scheme write)
        (image exif))

(define (show-line name value)
  (display "  ")
  (display name)
  (display ": ")
  (display value)
  (newline))

(define (show-file file)
  (display file)
  (newline)
  (let* ((exif (read-exif file))
         (place (exif-location exif)))
    (when (null? exif) (display "  no EXIF data\n"))
    (for-each (lambda (field)
                (show-line (car field) (exif-format (car field) (cdr field))))
              exif)
    (when place
      (show-line "map"
                 (string-append "https://www.openstreetmap.org/?mlat="
                                (number->string (car place))
                                "&mlon="
                                (number->string (cadr place)))))))

(for-each (lambda (file)
            (guard
                (e ((error-object? e)
                    (show-line "error" (error-object-message e))))
              (show-file file)))
          (cdr (command-line)))
