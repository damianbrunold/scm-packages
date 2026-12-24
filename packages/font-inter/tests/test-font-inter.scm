(import (scheme base)
        (scm fonts inter)
        (scm test)
        (scm truetype))

(test-runner-factory scm-test-runner)
(test-begin "font inter")

(test-group "inter"
  (test-equal 2048 (font-units-per-em inter-regular))
  ;; tabular figures: every digit as wide as every other
  (test-approximate (font-text-width inter-regular 12 "8888")
                    (font-text-width inter-regular 12 "1111")
                    1e-9)
  (test-assert (< (font-kerning inter-regular #\T #\o) 0))
  (test-assert (> (font-text-width inter-black 12 "Intern")
                  (font-text-width inter-regular 12 "Intern"))))

(test-group "kerning"
  ;; within a script it is kept, across scripts left out
  (test-assert (< (font-kerning inter-regular
                                (integer->char #x413)
                                (integer->char #x430))
                  0)) ; Га
  (test-equal 0 (font-kerning inter-regular #\A (integer->char #x423))) ; A, У
  (test-equal 427 (length (font-chars inter-regular))))

(test-group "characters"
  ;; Δ ω ά Ж я Ї ґ ₂ ³
  (for-each (lambda (font)
              (for-each (lambda (code)
                          (test-assert (pair?
                                        (cdr
                                         (font-glyph font
                                                     (integer->char code))))))
                        '(#x394 #x3C9 #x3AC #x416 #x44F #x407 #x491 #x2082
                          #xB3)))
            (list inter-regular inter-black)))

(test-end "font inter")
