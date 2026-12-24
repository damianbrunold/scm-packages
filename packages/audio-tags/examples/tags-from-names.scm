;; Sets artist, track and title of music files from their names, which look
;; like "Ada - 03 - Halo.mp3". Without --write it only shows what it would do.
;;
;;   scm tags-from-names.scm [--write] file ...
(import (scheme base)
        (scheme process-context)
        (scheme write)
        (srfi 13)
        (audio tags))

;; the text of the file's name, without folder and ending
(define (plain-name file)
  (let* ((slash (string-index-right file #\/))
         (name (if slash (string-drop file (+ slash 1)) file))
         (dot (string-index-right name #\.)))
    (if dot (string-take name dot) name)))

;; "a - b - c" -> ("a" "b" "c"), with at most n parts
(define (split s n)
  (let ((i (and (> n 1) (string-contains s " - "))))
    (if i
        (cons (string-take s i) (split (string-drop s (+ i 3)) (- n 1)))
        (list s))))

;; -> the changes, or #f if the name has another form
(define (name->tags file)
  (let* ((parts (split (plain-name file) 3))
         (track (and (= (length parts) 3) (string->number (cadr parts)))))
    (and (exact-integer? track)
         `((artist . ,(car parts))
           (track . ,track)
           (title . ,(list-ref parts 2))))))

(define arguments (cdr (command-line)))
(define write? (member "--write" arguments))

(for-each (lambda (file)
            (unless (string=? file "--write")
              (let ((tags (name->tags file)))
                (display file)
                (display ": ")
                (write (or tags "the name has another form"))
                (newline)
                (when (and tags write?) (update-audio-tags! file tags)))))
          arguments)
