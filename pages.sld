;; (pages): the documentation of the packages as HTML, in site/docs.
;;
;; The pages look like dabscm's own documentation and use its style sheets and
;; its search. For every package:
;;
;;   package-<name>.html           README.md, with lists of the pages below
;;   tutorial-<id>.html            docs/<id>.md
;;   example-<name>-<file>.html    examples/<file>
;;   <library>.html                the reference, from the docstrings
;;
;; They are made from installed packages, so they show what users get.
(define-library (pages)
  (import (scheme base)
          (scheme eval)
          (scheme file)
          (scheme read)
          (scheme write)
          (srfi 1)
          (srfi 13)
          (srfi 132)
          (scm doc)
          (scm fs)
          (scm html builder)
          (scm markdown)
          (scm module)
          (scm package)
          (build tutorials))
  (export package-page
          write-documentation)
  (begin

    (define (->text x)
      (let ((o (open-output-string)))
        (write x o)
        (get-output-string o)))

    (define (file->string file)
      (call-with-input-file file
        (lambda (port)
          (let loop ((parts '()))
            (let ((s (read-string 65536 port)))
              (if (eof-object? s)
                  (string-concatenate (reverse parts))
                  (loop (cons s parts))))))))

    ;; --- what there is ----------------------------------------------------

    ;; name: the package's; readme: Markdown; tutorials, examples, libraries:
    ;; lists of the records below
    (define-record-type pkg
      (make-pkg name description package readme tutorials examples libraries)
      pkg?
      (name pkg-name)
      (description pkg-description)
      (package pkg-package)
      (readme pkg-readme)
      (tutorials pkg-tutorials)
      (examples pkg-examples)
      (libraries pkg-libraries))

    (define-record-type tutorial
      (make-tutorial id title order summary body)
      tutorial?
      (id tut-id)
      (title tut-title)
      (order tut-order)
      (summary tut-summary)
      (body tut-body))

    ;; docs: ((name . docstring or #f) ...)
    (define-record-type library
      (make-library name docs)
      library?
      (name lib-name)
      (docs lib-docs))

    (define (package-page name) (string-append "package-" name ".html"))
    (define (tutorial-page id) (string-append "tutorial-" id ".html"))
    (define (example-page name file)
      (string-append "example-" name "-" file ".html"))
    (define (library-id name)
      (string-join (map (lambda (x)
                          (if (symbol? x) (symbol->string x) (->text x)))
                        name)
                   "-"))
    (define (library-page name) (string-append (library-id name) ".html"))

    (define (files-in dir suffix)
      (if (directory-exists? dir)
          (list-sort string<?
                     (filter (lambda (f) (string-suffix? suffix f))
                             (directory-files dir)))
          '()))

    (define (load-tutorial file)
      (let* ((t (read-tutorial file))
             (front (tutorial-front t))
             (get (lambda (key default)
                    (cond ((assq key front) => cdr)
                          (else default)))))
        (make-tutorial (tutorial-id t)
                       (get 'title (tutorial-id t))
                       (or (string->number (get 'order "999")) 999)
                       (get 'summary "")
                       (tutorial-body t))))

    (define (load-library name lib-dir)
      (let* ((form (call-with-input-file
                       (join-path lib-dir
                                  (string-append (library-id name) ".sld"))
                     read))
             (exports (append-map (lambda (clause)
                                    (if
                                     (and (pair? clause)
                                          (eq? (car clause) 'export))
                                     (map
                                      (lambda (e) (if (pair? e) (caddr e) e))
                                      (cdr clause))
                                     '()))
                                  (cddr form)))
             (env (environment name)))
        (make-library name
                      (map (lambda (symbol)
                             (cons (symbol->string symbol)
                                   ;; a macro has no docstring
                                   (guard (e (else #f))
                                     (let ((v (eval symbol env)))
                                       (and (procedure? v)
                                            (procedure-doc v))))))
                           (list-sort (lambda (a b)
                                        (string<? (symbol->string a)
                                                  (symbol->string b)))
                                      exports)))))

    (define (load-package p lib-dir)
      (let* ((name (package-field p 'name))
             (dir (join-path lib-dir name))
             (readme (join-path dir "README.md")))
        (make-pkg name
                  (or (package-field p 'description) "")
                  p
                  (if (file-exists? readme) (file->string readme) "")
                  (list-sort (lambda (a b) (< (tut-order a) (tut-order b)))
                             (map (lambda (f)
                                    (load-tutorial (join-path dir "docs" f)))
                                  (files-in (join-path dir "docs") ".md")))
                  (map (lambda (f)
                         (cons f (file->string (join-path dir "examples" f))))
                       (files-in (join-path dir "examples") ".scm"))
                  (map (lambda (l) (load-library l lib-dir))
                       (package-field-list p 'libraries)))))

    ;; --- links --------------------------------------------------------------

    ;; Calls (piece inner) for every part of html between open and close and
    ;; puts what it returns in place of open, the part and close.
    (define (replace-between html open close piece)
      (let loop ((from 0) (parts '()))
        (let* ((i (string-contains html open from))
               (start (and i (+ i (string-length open))))
               (end (and i (string-contains html close start))))
          (if end
              (loop (+ end (string-length close))
                    (cons* (piece (substring html start end))
                           (substring html from i)
                           parts))
              (string-concatenate (reverse
                                   (cons
                                    (substring html from (string-length html))
                                    parts)))))))

    ;; The page a link in a package's Markdown leads to. A link to a file
    ;; without a page gives a warning.
    (define (link-target target p all)
      (let* ((hash (or (string-index target #\#) (string-length target)))
             (file (substring target 0 hash))
             (anchor (substring target hash (string-length target)))
             (parts (string-tokenize file (lambda (c) (not (char=? c #\/)))))
             (base (if (null? parts) "" (last parts))))
        (cond ((or (string=? file "")
                   (string-prefix? "https://" file)
                   (string-prefix? "http://" file)
                   (string-prefix? "mailto:" file))
               target)
              ((equal? parts '("docs")) "#tutorials")
              ((and (string-suffix? ".md" base)
                    (any (lambda (q)
                           (find (lambda (t)
                                   (string=?
                                    base
                                    (string-append (tut-id t) ".md")))
                                 (pkg-tutorials q)))
                         all))
               =>
               (lambda (t) (string-append (tutorial-page (tut-id t)) anchor)))
              ((assoc base (pkg-examples p)) (example-page (pkg-name p) base))
              (else (for-each display
                              (list "  warning: package "
                                    (pkg-name p)
                                    " has a link to a file without a page: "
                                    target
                                    "\n"))
                    target))))

    ;; `code` that is a library, or a name one of the package's libraries
    ;; exports, links to it. The library with the longest name has it: the
    ;; shorter ones, such as (scm data), export the names of the others.
    (define (code-target code p)
      (let
          ((libs (list-sort (lambda (a b)
                              (> (length (lib-name a)) (length (lib-name b))))
                            (pkg-libraries p))))
        (cond ((find (lambda (l) (string=? (->text (lib-name l)) code)) libs)
               =>
               (lambda (l) (library-page (lib-name l))))
              ((find (lambda (l) (assoc code (lib-docs l))) libs)
               =>
               (lambda (l)
                 (string-append (library-page (lib-name l))
                                "#"
                                (entry-id l code))))
              (else #f))))

    (define (entry-id l name)
      (string-append "e"
                     (number->string (list-index
                                      (lambda (d) (string=? (car d) name))
                                      (lib-docs l)))))

    (define (unescape s)
      (define (replace s old new)
        (let ((i (string-contains s old)))
          (if i
              (string-append (substring s 0 i)
                             new
                             (replace (substring s
                                                 (+ i (string-length old))
                                                 (string-length s))
                                      old
                                      new))
              s)))
      (replace (replace (replace s "&lt;" "<") "&gt;" ">") "&amp;" "&"))

    (define (render markdown p all)
      (replace-between (replace-between
                        (markdown->html markdown 'heading-ids)
                        "href=\""
                        "\""
                        (lambda (target)
                          (string-append "href=\""
                                         (link-target target p all)
                                         "\"")))
                       "<code>"
                       "</code>"
                       (lambda (code)
                         (let ((to (code-target (unescape code) p)))
                           (if to
                               (string-append "<a class=\"xref\" href=\"" to
                                              "\"><code>" code "</code></a>")
                               (string-append "<code>" code "</code>"))))))

    ;; --- pages --------------------------------------------------------------

    (define (write-html file title nav main-class . main)
      (call-with-output-file file
        (lambda (port)
          (write-string "<!DOCTYPE html>\n" port)
          (write-string (html->string `(html
                                        (@ (lang "en"))
                                        (head
                                         (meta (@ (charset "utf-8")))
                                         (meta
                                          (@
                                           (name "viewport")
                                           (content
                                            "width=device-width, initial-scale=1")))
                                         (title ,title " — dabscm packages")
                                         (link
                                          (@ (rel "stylesheet")
                                             (href "assets/style.css"))))
                                        (body
                                         (header
                                          (div
                                           (h1
                                            (a (@ (href "../index.html"))
                                               "dabscm packages")))
                                          (div
                                           (@ (class "search-wrap"))
                                           (input
                                            (@
                                             (type "search")
                                             (id "search")
                                             (placeholder
                                              "Search the packages…")
                                             (autocomplete "off")
                                             (spellcheck "false")))
                                           (div
                                            (@ (class "search-results")
                                               (id "search-results")))))
                                         (div
                                          (@ (class "layout"))
                                          ,nav
                                          (main (@ (class ,main-class))
                                                ,@main))
                                         (script
                                          (@ (src "assets/search-index.js")))
                                         (script
                                          (@ (src "assets/search.js"))))))
                        port)
          (newline port))))

    (define (breadcrumb p . current)
      `(nav (@ (class "breadcrumb") (aria-label "Breadcrumb"))
            (a (@ (href "../index.html")) "All packages")
            (span (@ (class "sep")) "›")
            ,@(if (null? current)
                  `((span (@ (class "current")) ,(pkg-name p)))
                  `((a (@ (href ,(package-page (pkg-name p)))) ,(pkg-name p))
                    (span (@ (class "sep")) "›")
                    (span (@ (class "current")) ,(car current))))))

    ;; the pages of the package, and the other packages
    (define (package-nav p all active)
      (define (entry page text)
        `(a (@ (href ,page)
               ,@(if (string=? page active) '((class "active")) '()))
            ,text))
      `(nav (@ (class "tutorial-nav"))
            (h2 "Package " ,(pkg-name p))
            ,(entry (package-page (pkg-name p)) "Overview")
            ,@(if (null? (pkg-tutorials p))
                  '()
                  `((h3 "Tutorials")
                    ,@(map (lambda (t)
                             (entry (tutorial-page (tut-id t)) (tut-title t)))
                           (pkg-tutorials p))))
            ,@(if (null? (pkg-examples p))
                  '()
                  `((h3 "Examples")
                    ,@(map (lambda (e)
                             (entry (example-page (pkg-name p) (car e))
                                    (car e)))
                           (pkg-examples p))))
            (h3 "Reference")
            ,@(map (lambda (l)
                     (entry (library-page (lib-name l))
                            (->text (lib-name l))))
                   (pkg-libraries p))
            (h2 "Other packages")
            ,@(filter-map (lambda (q)
                            (and (not (eq? p q))
                                 (entry (package-page (pkg-name q))
                                        (pkg-name q))))
                          all)))

    (define (section id title . content)
      `((div (@ (class "section-heading") (id ,id)) (h2 ,title) (hr))
        ,@content))

    (define (card page name description)
      `(a (@ (class "lib-card scm") (href ,page))
          (span (@ (class "name")) ,name)
          (span (@ (class "desc")) ,description)))

    (define (write-package-page dir p all)
      (let* ((name (pkg-name p))
             (page (package-page name))
             (readme (pkg-readme p))
             ;; the lists come after the introduction
             (split (or (string-contains readme "\n## ")
                        (string-length readme)))
             (body (lambda (markdown)
                     `(div (@ (class "lib-preamble tutorial-body"))
                           ,(raw (render markdown p all))))))
        (write-html (join-path dir page)
                    name
                    (package-nav p all page)
                    "tutorial"
                    (breadcrumb p)
                    (body (substring readme 0 split))
                    `(p (@ (class "lib-tutorials")
                           (style "margin: 14px 0 28px"))
                        "Version "
                        ,(package-field (pkg-package p) 'version)
                        " · licence "
                        ,(or (package-field (pkg-package p) 'license)
                             "not stated"))
                    `(div ,@(if (null? (pkg-tutorials p))
                                '()
                                (section
                                 "tutorials"
                                 "Tutorials"
                                 `(div (@ (class "lib-grid"))
                                       ,@(map
                                          (lambda (t)
                                            (card (tutorial-page (tut-id t))
                                                  (tut-title t)
                                                  (tut-summary t)))
                                          (pkg-tutorials p)))))
                          ,@(section "reference" "Libraries"
                                     `(div
                                       (@ (class "lib-grid"))
                                       ,@(map
                                          (lambda (l)
                                            (card
                                             (library-page (lib-name l))
                                             (->text (lib-name l))
                                             (string-append
                                              (number->string
                                               (length (lib-docs l)))
                                              " bindings")))
                                          (pkg-libraries p)))))
                    (if (string-null? (string-trim-both
                                       (string-drop readme split)))
                        ""
                        (body (string-drop readme split))))))

    (define (write-tutorial-page dir t p all)
      (let ((page (tutorial-page (tut-id t))))
        (write-html (join-path dir page)
                    (tut-title t)
                    (package-nav p all page)
                    "tutorial"
                    (breadcrumb p (tut-title t))
                    `(div (@ (class "lib-preamble tutorial-body"))
                          ,(raw (render (tut-body t) p all))))))

    (define (write-example-page dir e p all)
      (let ((page (example-page (pkg-name p) (car e))))
        (write-html (join-path dir page)
                    (car e)
                    (package-nav p all page)
                    "tutorial"
                    (breadcrumb p (car e))
                    `(div (@ (class "lib-preamble tutorial-body"))
                          (h1 ,(car e))
                          (pre (code ,(cdr e)))))))

    (define (write-library-page dir l p all)
      (let ((page (library-page (lib-name l)))
            (name (->text (lib-name l))))
        (write-html (join-path dir page)
                    name
                    `(nav (@ (class "toc"))
                          (h2 "Bindings")
                          ,@(map (lambda (d)
                                   `(a (@
                                        (href
                                         ,(string-append
                                           "#"
                                           (entry-id l (car d))))
                                        (data-name ,(car d)))
                                       ,(car d)))
                                 (lib-docs l)))
                    "reference"
                    (breadcrumb p name)
                    `(div (@ (class "lib-title scm")) ,name)
                    `(p (@ (class "lib-tutorials"))
                        "In the package "
                        (a (@ (href ,(package-page (pkg-name p))))
                           ,(pkg-name p)))
                    `(div (@ (class "toolbar"))
                          (input (@ (type "search")
                                    (id "export-filter")
                                    (placeholder
                                     "Filter exports in this library…")
                                    (autocomplete "off")
                                    (spellcheck "false"))))
                    `(p (@ (class "export-count"))
                        ,(number->string (length (lib-docs l)))
                        " bindings")
                    `(div ,@(map (lambda (d)
                                   `(div
                                     (@ (class "entry")
                                        (id ,(entry-id l (car d)))
                                        (data-name ,(car d)))
                                     (div (@ (class "entry-name")) ,(car d))
                                     ,(if
                                       (cdr d)
                                       `(pre (@ (class "entry-doc")) ,(cdr d))
                                       '(div
                                         (@ (class "nodoc"))
                                         "(no docstring; see the package's overview and tutorials)"))))
                                 (lib-docs l))))))

    ;; what search.js of dabscm's documentation reads
    (define (write-search-index file all)
      (define (js s)
        (string-concatenate (append '("\"")
                                    (map
                                     (lambda (c)
                                       (case c
                                         ((#\" #\\) (string #\\ c))
                                         ((#\newline) " ")
                                         ((#\<) "\\u003c")
                                         (else (string c))))
                                     (string->list s))
                                    '("\""))))
      (call-with-output-file file
        (lambda (port)
          (define (entry kind name label page . anchor)
            (for-each (lambda (s) (write-string s port))
                      `("{\"k\":"
                        ,(js kind)
                        ",\"n\":"
                        ,(js name)
                        ",\"l\":"
                        ,(js label)
                        ",\"id\":"
                        ,(js (string-drop-right page 5)) ; without .html
                        ,@(if (null? anchor)
                              '()
                              `(",\"a\":" ,(js (car anchor))))
                        "},\n")))
          (write-string "window.SEARCH_INDEX = [\n" port)
          (for-each (lambda (p)
                      (entry "lib"
                             (pkg-name p)
                             (pkg-description p)
                             (package-page (pkg-name p)))
                      (for-each (lambda (t)
                                  (entry "tut"
                                         (tut-title t)
                                         "tutorial"
                                         (tutorial-page (tut-id t))))
                                (pkg-tutorials p))
                      (for-each (lambda (l)
                                  (entry
                                   "lib"
                                   (->text (lib-name l))
                                   (string-append "package " (pkg-name p))
                                   (library-page (lib-name l))))
                                (pkg-libraries p)))
                    all)
          (for-each (lambda (p)
                      (for-each (lambda (l)
                                  (for-each
                                   (lambda (d)
                                     (entry "sym"
                                            (car d)
                                            (->text (lib-name l))
                                            (library-page (lib-name l))
                                            (entry-id l (car d))))
                                   (lib-docs l)))
                                (pkg-libraries p)))
                    all)
          (write-string "];\n" port))))

    ;; Writes the pages of the packages installed in root to dir, which it
    ;; empties before. packages: the same ones as the index describes them. assets: the directory documentation/assets of dabscm.
    (define (write-documentation root packages dir assets)
      (let ((lib-dir (join-path root "lib")))
        (module-search-path! (cons lib-dir (module-search-path)))
        (let* ((all (map (lambda (p) (load-package p lib-dir))
                         (list-sort (lambda (a b)
                                      (string<? (package-field a 'name)
                                                (package-field b 'name)))
                                    packages)))
               (ids (append-map (lambda (p) (map tut-id (pkg-tutorials p)))
                                all)))
          (unless (= (length ids) (length (delete-duplicates ids)))
            (error "two packages have a tutorial of the same name" ids))
          (when (directory-exists? dir) (delete-directory dir))
          (make-directory (join-path dir "assets"))
          (call-with-output-file (join-path dir "assets" "style.css")
            (lambda (port)
              (for-each (lambda (f)
                          (write-string (file->string (join-path assets f))
                                        port)
                          (newline port))
                        '("style.css" "site.css"))))
          (copy-file (join-path assets "search.js")
                     (join-path dir "assets" "search.js"))
          (write-search-index (join-path dir "assets" "search-index.js") all)
          (for-each (lambda (p)
                      (write-package-page dir p all)
                      (for-each (lambda (t) (write-tutorial-page dir t p all))
                                (pkg-tutorials p))
                      (for-each (lambda (e) (write-example-page dir e p all))
                                (pkg-examples p))
                      (for-each (lambda (l) (write-library-page dir l p all))
                                (pkg-libraries p)))
                    all))))))
