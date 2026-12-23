(define-library (text distance)
  (import (scheme base)
          (srfi 95))
  (export closest-strings
          edit-distance
          string-similarity)
  (begin

    (define (edit-distance a b)
      "Syntax: (edit-distance a b)
Library: (text distance)
Description: The Levenshtein distance of two strings: how many characters
  have to be inserted, deleted or replaced to turn a into b.
Example:
  (edit-distance \"kitten\" \"sitting\") => 3"
      (let* ((a (string->vector a))
             (b (string->vector b))
             (n (vector-length b))
             ;; distances of the part of a so far to every prefix of b
             (row (make-vector (+ n 1) 0)))
        (do ((j 0 (+ j 1))) ((> j n)) (vector-set! row j j))
        (do ((i 0 (+ i 1))) ((= i (vector-length a)) (vector-ref row n))
          (let loop ((j 0)
                     (diagonal (vector-ref row 0)))
            (if (= j 0) (vector-set! row 0 (+ i 1)))
            (when (< j n)
              (let ((above (vector-ref row (+ j 1))))
                (vector-set! row
                             (+ j 1)
                             (min (+ above 1)
                                  (+ (vector-ref row j) 1)
                                  (+ diagonal
                                     (if
                                      (char=? (vector-ref a i)
                                              (vector-ref b j))
                                      0
                                      1))))
                (loop (+ j 1) above)))))))

    (define (string-similarity a b)
      "Syntax: (string-similarity a b)
Library: (text distance)
Description: How alike two strings are, an exact number from 0 (nothing in
  common) to 1 (equal): 1 minus the edit distance divided by the length of
  the longer string.
Example:
  (string-similarity \"kitten\" \"sitting\") => 4/7"
      (let ((n (max (string-length a) (string-length b))))
        (if (= n 0) 1 (- 1 (/ (edit-distance a b) n)))))

    (define (closest-strings s candidates max-distance)
      "Syntax: (closest-strings s candidates max-distance)
Library: (text distance)
Description: The strings of the list candidates whose edit distance to s is
  at most max-distance, closest first, for messages such as \"did you
  mean ...?\". Equally close ones keep their order.
Example:
  (closest-strings \"instal\" '(\"update\" \"install\" \"list\") 2)
    => (\"install\")"
      (let loop ((cs candidates) (hits '()))
        (if (null? cs)
            (map cdr (sort (reverse hits) (lambda (x y) (< (car x) (car y)))))
            (let ((d (edit-distance s (car cs))))
              (loop (cdr cs)
                    (if (<= d max-distance)
                        (cons (cons d (car cs)) hits)
                        hits))))))))
