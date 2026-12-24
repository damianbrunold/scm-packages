;; Lists the music in a folder and everything below it, as CSV.
;;
;;   scm music-list.scm folder > music.csv
(import (scheme base)
        (scheme process-context)
        (scheme write)
        (srfi 13)
        (scm fs-find)
        (audio tags))

(define endings '(".mp3" ".flac" ".m4a" ".ogg" ".opus"))

(define (music? file)
  (let loop ((endings endings))
    (and (pair? endings)
         (or (string-suffix-ci? (car endings) file) (loop (cdr endings))))))

;; 215.4 -> "3:35"
(define (seconds->text s)
  (let* ((s (exact (round s)))
         (rest (number->string (modulo s 60))))
    (string-append (number->string (quotient s 60))
                   ":"
                   (string-pad rest 2 #\0))))

(define (quoted s)
  (string-append "\""
                 (string-concatenate (map
                                      (lambda (c)
                                        (if (char=? c #\") "\"\"" (string c)))
                                      (string->list s)))
                 "\""))

(define (list-file file)
  (let* ((tags (read-audio-tags file))
         (duration (assq 'duration (read-audio-properties file)))
         (track (audio-tag-ref tags 'track)))
    (write-string (string-join (list (quoted
                                      (string-join
                                       (audio-tag-values tags 'artist)
                                       ", "))
                                     (quoted (audio-tag-ref tags 'album ""))
                                     (if track (number->string track) "")
                                     (quoted (audio-tag-ref tags 'title ""))
                                     (if duration
                                         (seconds->text (cdr duration))
                                         "")
                                     (quoted file))
                               ","))
    (newline)))

(define arguments (cdr (command-line)))

(if (null? arguments)
    (display "usage: scm music-list.scm folder\n")
    (begin
      (display "artist,album,track,title,duration,file\n")
      (for-each (lambda (file)
                  (guard
                      (e ((error-object? e)
                          (write-string
                           (string-append file ": "
                                          (error-object-message e)
                                          "\n")
                           (current-error-port))))
                    (list-file file)))
                (find-file (car arguments)
                           '(type . file)
                           (cons 'predicate music?)))))
