(import (scheme base)
        (scm fonts roboto-slab)
        (scm test)
        (scm truetype))

(test-runner-factory scm-test-runner)
(test-begin "font roboto-slab")

(test-group "roboto slab"
  (test-equal 2048 (font-units-per-em roboto-slab-regular))
  (test-equal 2146 (font-ascent roboto-slab-bold))
  (test-equal -555 (font-descent roboto-slab-bold))
  (test-assert (< (font-kerning roboto-slab-regular #\T #\o) 0))
  (test-assert (pair? (cdr (font-glyph roboto-slab-bold #\xFC))))
  (test-assert (> (font-text-width roboto-slab-bold 12 "Intern")
                  (font-text-width roboto-slab-regular 12 "Intern")))
  ;; embeddable, as the PDF writer needs it
  (let
      ((back (read-truetype (font->truetype roboto-slab-bold "Roboto Slab"
                                            "Bold"))))
    (test-equal (font-glyph roboto-slab-bold #\g) (font-glyph back #\g))))

(test-group "characters"
  ;; Δ ω ά Ж я Ї ґ ₂ ³
  (for-each (lambda (font)
              (for-each (lambda (code)
                          (test-assert (pair?
                                        (cdr
                                         (font-glyph font
                                                     (integer->char code))))))
                        '(#x394 #x3C9 #x3AC #x416 #x44F #x407 #x491)))
            (list roboto-slab-regular roboto-slab-bold)))

(test-end "font roboto-slab")
