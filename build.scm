;; Tests, builds and publishes the packages in packages/.
;;
;;   scm build.scm test [name ...]      run the tests on Java, C# and native
;;   scm build.scm build [name ...]     test, then make dist/<name>-<version>.slz
;;   scm build.scm publish [name ...]   test, build, and add to site/ the
;;                                      versions that are not there yet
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
        (srfi 18)
        (srfi 132)
        (scm fs)
        (scm module)
        (scm package)
        (scm system))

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
(define generate-tutorial-tests
  (begin
    (module-search-path! (cons dabscm (module-search-path)))
    (eval 'generate-tutorial-tests (environment '(build tutorials)))))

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
    (say "  built " (base-name file))
    file))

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
          (let ((files (map build new)))
            (exit (pkg-command (append '("publish")
                                       files
                                       (list "--to"
                                             (in "site")
                                             "--key-file"
                                             key-file)))))))))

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
          ((string=? command "refresh")
           (exit (pkg-command (list "refresh"
                                    (in "site")
                                    "--key-file"
                                    key-file))))
          (else (say
                 "usage: scm build.scm test|build|publish [name ...] | refresh")
                (exit 2)))))
