(import (scheme base)
        (scm test)
        (text distance))

(test-runner-factory scm-test-runner)
(test-begin "text distance")

(for-each (lambda (t)
            (test-equal (caddr t) (edit-distance (car t) (cadr t)))
            (test-equal (caddr t) (edit-distance (cadr t) (car t))))
          '(("" "" 0)
            ("" "abc" 3)
            ("abc" "abc" 0)
            ("kitten" "sitting" 3)
            ("flaw" "lawn" 2)
            ("ab" "ba" 2)
            ("grün" "grun" 1)))

(test-equal 1 (string-similarity "" ""))
(test-equal 0 (string-similarity "abc" "xyz"))
(test-equal 4/7 (string-similarity "kitten" "sitting"))

(define commands '("list" "install" "update" "remove"))
(test-equal '("install") (closest-strings "instal" commands 2))
(test-equal '() (closest-strings "frobnicate" commands 2))
(test-equal '("bat" "cat" "coat")
            (closest-strings "bat" '("coat" "cat" "bat") 2))

(test-end "text distance")
