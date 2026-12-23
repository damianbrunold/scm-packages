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
        (scheme file)
        (scheme process-context)
        (scheme read)
        (scheme write)
        (srfi 1)
        (srfi 13)
        (srfi 132)
        (scm fs)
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

(define (test-package name)
  (let* ((dir (in "packages" name "tests"))
         (files (if (directory-exists? dir)
                    (filter (lambda (f)
                              (and (string-prefix? "test" f)
                                   (string-suffix? ".scm" f)))
                            (list-sort string<? (directory-files dir)))
                    '())))
    (when (null? files) (fail name " has no tests"))
    (for-each (lambda (file)
                (for-each (lambda (runtime)
                            (let* ((r (run-program/capture
                                       (append (cdr runtime)
                                               (list (join-path dir file)))
                                       `((env
                                          (("SCM_PACKAGE_PATH"
                                            .
                                            ,library-path)))
                                         (work-dir ,dir))))
                                   (output
                                    (string-append (cadr r) (caddr r))))
                              ;; the test runner exits with 0 also after failures
                              (if (and (eqv? (car r) 0)
                                       (string-contains output " OK")
                                       (not
                                        (string-contains-ci output "fail"))
                                       (not
                                        (string-contains-ci output "error")))
                                  (say "  ok    " name "/" file " ("
                                       (car runtime)
                                       ")")
                                  (begin
                                    (say output)
                                    (fail name "/" file " failed ("
                                          (car runtime)
                                          ")")))))
                          runtimes))
              files)))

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
          (for-each test-package new)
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
    (cond ((string=? command "test") (for-each test-package names))
          ((string=? command "build")
           (for-each test-package names)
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
