;; Tests, builds and publishes the packages in packages/.
;;
;;   scm build.scm test [name ...]      run the tests on Java, C# and native
;;   scm build.scm build [name ...]     test, then make dist/<name>-<version>.slz
;;   scm build.scm publish [name ...]   test, build, and add to site/ the
;;                                      versions that are not there yet
;;   scm build.scm page                 make site/index.html and site/docs, the
;;                                      documentation (publish does, too)
;;   scm build.scm refresh              sign site/index anew (every 180 days)
;;
;; Without names: all packages. The runtimes are those of the dabscm checkout
;; in ../dabscm (another one: DABSCM_DIR). Publishing asks for the passphrase
;; of the signing key (see scm pkg keygen). Then upload site/.

(import (scheme base)
        (scheme eval)
        (scheme file)
        (scheme process-context)
        (scheme read)
        (scheme write)
        (srfi 1)
        (srfi 13)
        (only (srfi 14) char-set:digit)
        (srfi 18)
        (srfi 132)
        (scm fs)
        (scm html builder)
        (scm module)
        (scm package)
        (scm system)
        (scm zip))

(define base (directory-name (absolute-path script-name)))
(define (in . parts) (apply join-path base parts))
(define dabscm
  (or (get-environment-variable "DABSCM_DIR")
      (join-path (directory-name base) "dabscm")))

(define (say . parts)
  (for-each display parts)
  (newline))

(define (fail . parts)
  (apply say "build.scm: " parts)
  (exit 1))

;; --- packages ----------------------------------------------------------------

(define all-names
  (filter (lambda (d) (file-exists? (in "packages" d "package.scm")))
          (list-sort string<? (directory-directories (in "packages")))))

(define (description name)
  (call-with-input-file (in "packages" name "package.scm") read))

(define (dependencies name)
  (map car (package-field-list (description name) 'depends)))

;; names, each after those it depends on
(define (in-order names)
  (define (visit name done path)
    (cond ((member name done) done)
          ((member name path) (fail "circular dependency of " name))
          (else (cons name
                      (fold (lambda (d done)
                              (if (member d names)
                                  (visit d done (cons name path))
                                  done))
                            done
                            (dependencies name))))))
  (reverse (fold (lambda (n done) (visit n done '())) '() names)))

;; --- tests -------------------------------------------------------------------

(define windows? (eq? (sys-platform) 'windows))
(define (exe path) (if windows? (string-append path ".exe") path))

(define runtimes
  `(("java" "java" "-jar" ,(join-path dabscm "scm-java" "scm.jar"))
    ("csharp"
     ,(exe (join-path dabscm "scm-csharp" "repl" "bin" "Release" "net10.0"
                      "scm")))
    ("native" ,(exe (join-path dabscm "scm-native" "build" "scm")))))

;; the libraries of all packages here, as if they were installed
(define library-path
  (string-join (map (lambda (n) (in "packages" n "lib")) all-names)
               (if windows? ";" ":")))

;; Every example of docs/*.md is a test: the generator of dabscm's own
;; tutorials writes them to tests/tests_tutorial_<name>.scm (not in git).
(module-search-path! (cons* base dabscm (module-search-path)))
(define generate-tutorial-tests
  (eval 'generate-tutorial-tests (environment '(build tutorials))))
(define package-page (eval 'package-page (environment '(pages))))
(define write-documentation
  (eval 'write-documentation (environment '(pages))))

;; -> ((label command directory) ...)
(define (package-tests name)
  (let ((dir (in "packages" name "tests"))
        (docs (in "packages" name "docs")))
    (unless (directory-exists? dir) (fail name " has no tests"))
    (when (directory-exists? docs) (generate-tutorial-tests docs dir))
    (let
        ((files (filter (lambda (f)
                          (and (string-prefix? "test" f)
                               (string-suffix? ".scm" f)))
                        (list-sort string<? (directory-files dir)))))
      (when (null? files) (fail name " has no tests"))
      (append-map (lambda (file)
                    (map (lambda (runtime)
                           (list (string-append name "/" file " ("
                                                (car runtime)
                                                ")")
                                 (append (cdr runtime)
                                         (list (join-path dir file)))
                                 dir))
                         runtimes))
                  files))))

;; -> #f, or the output of the failed test
(define (run-test t)
  (let* ((r (run-program/capture (cadr t)
                                 `((env
                                    (("SCM_PACKAGE_PATH" . ,library-path)))
                                   (work-dir ,(caddr t)))))
         (output (string-append (cadr r) (caddr r))))
    ;; the test runner exits with 0 also after failures
    (and (not (and (eqv? (car r) 0)
                   (string-contains output " OK")
                   (not (string-contains output "FAIL"))))
         output)))

(define jobs 6)

(define (test-packages names)
  (let* ((tests (list->vector (append-map package-tests names)))
         (next 0)
         (failed '())
         (lock (make-mutex)))
    (define (locked thunk)
      (mutex-lock! lock)
      (let ((v (thunk)))
        (mutex-unlock! lock)
        v))
    (define (work)
      (let ((t (locked (lambda ()
                         (and (< next (vector-length tests))
                              (let ((t (vector-ref tests next)))
                                (set! next (+ next 1))
                                t))))))
        (when t
          (let ((output (guard (e (else "cannot run")) (run-test t))))
            (locked (lambda ()
                      (when output
                        (set! failed (cons (car t) failed))
                        (say output))
                      (say (if output "  FAIL  " "  ok    ") (car t)))))
          (work))))
    (let
        ((threads (map (lambda (i) (thread-start! (make-thread work)))
                       (iota jobs))))
      (for-each thread-join! threads))
    (unless (null? failed)
      (fail (length failed)
            " failed: "
            (string-join (reverse failed) ", ")))))

;; --- commands ----------------------------------------------------------------

(define (build name)
  (let ((file (build-package (in "packages" name) (in "dist"))))
    ;; dabscm before 3.2.0 leaves docs/ and examples/ out
    (when
        (and (directory-exists? (in "packages" name "docs"))
             (not (any (lambda (entry)
                         (string-prefix? (string-append name "/docs/") entry))
                       (entry-names file))))
      (delete-file file)
      (fail "the archive has no documentation: this needs dabscm 3.2.0"))
    (say "  built " (base-name file))
    file))

(define (entry-names file)
  (let* ((zip (open-input-zip-file file))
         (names (zip-entry-names zip)))
    (close-input-zip zip)
    names))

(define key-file
  (or (get-environment-variable "SCM_PACKAGE_KEY")
      (join-path (special-folder-application-data) "dabscm" "signing-key")))

(define (published? name)
  (file-exists? (in "site" "packages"
                    (string-append name "-"
                                   (package-field (description name) 'version)
                                   ".slz"))))

(define (publish names)
  (let ((new (remove published? names)))
    (if (null? new)
        (say "Nothing to publish: all versions are in site/ already.")
        (begin
          (test-packages new)
          (let* ((files (map build new))
                 (code (pkg-command (append
                                     '("publish")
                                     files
                                     (list "--to"
                                           (in "site")
                                           "--key-file"
                                           key-file)))))
            (unless (eqv? code 0) (exit code)))))
    (write-page)))

;; --- the page for browsers -----------------------------------------------------

(define style
  "
:root { color-scheme: light dark; --dim: light-dark(#5c5c58, #a5a5a0);
  --line: light-dark(#dddcd6, #3b3b38); --box: light-dark(#f4f3ee, #262624); }
body { font: 16px/1.55 system-ui, sans-serif; max-width: 46rem;
  margin: 0 auto; padding: 2.5rem 1.25rem 4rem;
  background: light-dark(#fff, #1b1b1a); color: light-dark(#1d1d1b, #ecebe6); }
h1 { font-size: 1.7rem; margin: 0 0 .5rem; }
h2 { font-size: 1.2rem; margin: 0; }
h2 span, .meta { color: var(--dim); font-weight: normal; font-size: .9rem; }
article { border-top: 1px solid var(--line); padding: 1.4rem 0; }
article p { margin: .35rem 0; }
code { font-family: ui-monospace, monospace; font-size: .9em; }
pre { background: var(--box); padding: .6rem .8rem; border-radius: 6px;
  overflow-x: auto; margin: .7rem 0; }
.libraries code { display: inline-block; margin-right: .9rem; }
")

(define (text x)
  (let ((o (open-output-string)))
    (write x o)
    (get-output-string o)))

(define (size-text bytes)
  (string-append (number->string (max 1 (round (/ bytes 1024)))) " KB"))

(define (package-article p)
  (let* ((name (package-field p 'name))
         (version (package-field p 'version))
         (file (string-append "packages/" name "-" version ".slz"))
         (deps (package-field-list p 'depends)))
    `(article (@ (id ,name))
              (h2 ,name " " (span ,version))
              (p ,(or (package-field p 'description) ""))
              (pre (code "scm install " ,name))
              (p (a (@ (href ,(string-append "docs/" (package-page name))))
                    "Documentation"))
              (p (@ (class "libraries"))
                 ,@(append-map (lambda (l) (list `(code ,(text l)) " "))
                               (package-field-list p 'libraries)))
              (p (@ (class "meta"))
                 ,(string-join (append (list
                                        (string-append
                                         "Licence "
                                         (or (package-field p 'license)
                                             "not stated"))
                                        (string-append
                                         "published "
                                         (string-take
                                          (package-field p 'published)
                                          10)))
                                       (if
                                        (package-field p 'dabscm)
                                        (list
                                         (string-append
                                          "for dabscm "
                                          (package-field p 'dabscm)
                                          " or later"))
                                        '())
                                       (if
                                        (pair? deps)
                                        (list
                                         (string-append
                                          "needs "
                                          (string-join (map car deps) ", ")))
                                        '()))
                               " · ")
                 " · "
                 (a (@ (href ,file))
                    "archive, "
                    ,(size-text (package-field p 'size)))))))

;; the newest version of each package that is not withdrawn: the index lists
;; the versions of a package together
(define (newest packages)
  (let ((usable (remove (lambda (p) (package-field p 'withdrawn)) packages)))
    (filter-map (lambda (name)
                  (let
                      ((versions (filter
                                  (lambda (p)
                                    (string=? (package-field p 'name) name))
                                  usable)))
                    (fold (lambda (p best) (if (newer? p best) p best))
                          (car versions)
                          (cdr versions))))
                (delete-duplicates (map (lambda (p) (package-field p 'name))
                                        usable)))))

(define (newer? p q)
  (define (numbers p)
    (map string->number
         (string-tokenize (package-field p 'version) char-set:digit)))
  (let loop ((a (numbers p))
             (b (numbers q)))
    (cond ((or (null? a) (null? b)) (pair? a))
          ((= (car a) (car b)) (loop (cdr a) (cdr b)))
          (else (> (car a) (car b))))))

;; site/ as users see it. Its name lets it have libraries named (scm ...).
(define (site-repository)
  (make-repository "dabscm" (in "site") (list (signing-key-public key-file))))

;; site/docs, from the published archives, not from packages/: what is changed
;; there may not be published yet
(define (write-docs packages)
  (let ((root (mktempdir)))
    (package-repositories (list (site-repository))
                          (lambda ()
                            (install-packages
                             root
                             (map (lambda (p) (package-field p 'name))
                                  packages))))
    (write-documentation root packages
                         (in "site" "docs")
                         (join-path dabscm "documentation" "assets"))
    (delete-directory root)))

(define (write-page)
  (let ((packages (newest (read-repository (site-repository)))))
    (write-docs packages)
    (call-with-output-file (in "site" "index.html")
      (lambda (port)
        (write-string "<!doctype html>\n" port)
        (write-string (html->string `(html
                                      (@ (lang "en"))
                                      (head
                                       (meta (@ (charset "utf-8")))
                                       (meta
                                        (@
                                         (name "viewport")
                                         (content
                                          "width=device-width, initial-scale=1")))
                                       (title "dabscm packages")
                                       (style ,(raw style)))
                                      (body
                                       (h1 "dabscm packages")
                                       (p
                                        "Scheme libraries for dabscm, for its Java, C# and native "
                                        "implementations. Install one with "
                                        (code "scm install <name>")
                                        ", or list them with "
                                        (code "scm pkg search")
                                        ". dabscm checks every download against the signed "
                                        (a (@ (href "index")) "index")
                                        ".")
                                       ,@(map package-article packages))))
                      port)))
    (say "Wrote site/index.html and site/docs: "
         (length packages)
         " packages")))

(let* ((args script-arguments)
       (command (if (pair? args) (car args) ""))
       (names (if (and (pair? args) (pair? (cdr args)))
                  (cdr args)
                  all-names)))
  (for-each (lambda (n) (unless (member n all-names) (fail "no package " n)))
            names)
  (let ((names (in-order names)))
    (cond ((string=? command "test") (test-packages names))
          ((string=? command "build")
           (test-packages names)
           (for-each build names))
          ((string=? command "publish") (publish names))
          ((string=? command "page") (write-page))
          ((string=? command "refresh")
           (exit (pkg-command (list "refresh"
                                    (in "site")
                                    "--key-file"
                                    key-file))))
          (else (say
                 "usage: scm build.scm test|build|publish [name ...] | page | refresh")
                (exit 2)))))
