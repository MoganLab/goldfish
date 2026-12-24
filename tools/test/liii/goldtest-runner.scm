;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;

(define-library (liii goldtest-runner)
  (import (scheme base)
    (scheme file)
    (liii list)
    (liii os)
    (liii path)
    (liii sys)
    (liii par)
    (liii string)
    (liii either)
    (liii subprocess)
    (liii format base)
    (liii format color)
    (liii goldtest-project)
    (liii goldtest-cache)
    (liii goldtest-cache-deps)
    (liii goldtest-runner-report)
  ) ;import
  (export goldfish-cmd run-test-file run-tests-parallel %parallel-result
    %process-exit-code %captured-stdout %captured-stderr *test-cache-force*
    set-test-cache-force! test-cache-force? %cache-check %cache-record
    %parallel-cached-result %run-one-parallel-test display-fail-log cleanup-log
    failed-test-files display-summary %dump-captured-tail %report-test-failure
    cached-count-bump! cached-count-reset! %count-cached-results %shorten-home
    %runnable-line %test-rerun-line
  ) ;export
  (begin

    (define *test-cache-force* #f)

    (define (set-test-cache-force! flag)
      (set! *test-cache-force* (and flag #t))
    ) ;define

    (define (test-cache-force?)
      *test-cache-force*
    ) ;define

    (define (%test-cache-key test-file)
      (test-action-key test-file (caddr (%test-execution-context test-file)))
    ) ;define

    (define (%cache-check test-file . maybe-force)
      (let ((force-flag (if (pair? maybe-force) (car maybe-force) *test-cache-force*)))
        (catch #t
          (lambda ()
            (and (not force-flag)
              (file-exists? test-file)
              (not (test-no-cache-directive? test-file))
              (let ((key (%test-cache-key test-file)))
                (and (test-cache-hit? (test-cache-path key)) key)
              ) ;let
            ) ;and
          ) ;lambda
          (lambda args #f)
        ) ;catch
      ) ;let
    ) ;define

    (define (%cache-record test-file exit-code . maybe-force)
      (catch #t
        (lambda ()
          (when (and (file-exists? test-file)
                  (not (test-no-cache-directive? test-file))
                  (zero? exit-code)
                ) ;and
            (let ((key (%test-cache-key test-file)))
              (test-cache-record! (test-cache-path key) exit-code)
            ) ;let
          ) ;when
        ) ;lambda
        (lambda args #f)
      ) ;catch
    ) ;define

    (define (goldfish-cmd . maybe-test-file)
      (let ((test-file (and (pair? maybe-test-file) (car maybe-test-file))))
        (string-append (executable) (%goldfish-cmd-flags test-file))
      ) ;let
    ) ;define

    (define (%test-execution-context test-file)
      (let* ((project-root (%find-project-root (getcwd)))
             (domain (%find-domain-for-test-file test-file))
             (root
               (and domain (string-trim-right (cdr (assq 'root domain)) #\/))
             ) ;root
             (tests-prefix
               (and domain (string-append (cdr (assq 'tests domain)) "/"))
             ) ;tests-prefix
             (local-file (if (and tests-prefix (string-starts? test-file tests-prefix))
                           (substring test-file (string-length tests-prefix))
                           test-file
                         ) ;if
             ) ;local-file
            ) ;
        (if (and domain project-root root (> (string-length root) 0))
          (let* ((cwd (path->string (path-join project-root root)))
                 (run-file (if (string-starts? test-file "tests/")
                             test-file
                             (string-append "tests/" local-file)
                           ) ;if
                 ) ;run-file
                ) ;
            (list cwd run-file (%goldfish-cmd-flags run-file domain))
          ) ;let*
          (list #f test-file (%goldfish-cmd-flags test-file domain))
        ) ;if
      ) ;let*
    ) ;define

    (define (%test-command test-file)
      (let ((context (%test-execution-context test-file)))
        (cons (string-append (executable) (caddr context) (cadr context)) context)
      ) ;let
    ) ;define

    (define (%test-timeout-seconds)
      (let ((env (getenv "GOLDFISH_TEST_TIMEOUT")))
        (let ((n (and env (string->number env))))
          (if (and n (real? n) (>= n 1)) (exact (floor n)) 300)
        ) ;let
      ) ;let
    ) ;define

    (define (%run-test-process cmd stdout-mode cwd)
      (let ((res
              (catch #t
                (lambda ()
                  (run-either cmd
                    :cwd     cwd
                    :stdin   'null
                    :stdout  stdout-mode
                    :stderr  'stdout
                    :timeout (%test-timeout-seconds)
                  ) ;run-either
                ) ;lambda
                (lambda args (from-left (make-process-error -1 "" "" cmd)))
              ) ;catch
            ) ;res
           ) ;
        (if (either-right? res)
          (cons 0 #f)
          (let ((code (process-error-code (to-left res))))
            (cons (if (integer? code) code -1) (eqv? code -1))
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%test-rerun-line test-file)
      (catch #t
        (lambda ()
          (let* ((context (%test-execution-context test-file))
                 (cwd (car context))
                 (root (and cwd (%find-project-root cwd)))
                ) ;
            (string-append (%shorten-home (executable))
              " test -V "
              (if root (%rerun-test-path root cwd (cadr context) test-file) test-file)
            ) ;string-append
          ) ;let*
        ) ;lambda
        (lambda args #f)
      ) ;catch
    ) ;define

    (define (run-test-file test-file . maybe-verbose)
      (let ((verbose? (and (pair? maybe-verbose) (car maybe-verbose))))
        (let ((cache-key (%cache-check test-file)))
          (if cache-key
            (begin
              (cached-count-bump!)
              (cons test-file 0)
            ) ;begin
            (let* ((command (%test-command test-file))
                   (cmd (car command))
                   (context (cdr command))
                  ) ;
              (display "\n----------->\n")
              (display (%runnable-line (car context) cmd))
              (newline)
              (flush-output-port (current-output-port))
              (let* ((result (%run-test-process cmd 'inherit (car context)))
                     (code (car result))
                     (timeout? (cdr result))
                    ) ;
                (%print-serial-result code timeout?)
                (%cache-record test-file code)
                (cons test-file code)
              ) ;let*
            ) ;let*
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (%print-serial-result code timeout?)
      (if timeout?
        (show #t
          (as-red "FAIL")
          " (timeout "
          (number->string (%test-timeout-seconds))
          "s, killed)\n"
        ) ;show
        (if (zero? code)
          (show #t (as-green "PASS") "\n")
          (show #t (as-red "FAIL") " exit-code=" (number->string code) "\n")
        ) ;if
      ) ;if
    ) ;define

    (define (%run-one-parallel-test pair total tmo cache-force . maybe-verbose)
      (let* ((verbose? (and (pair? maybe-verbose) (car maybe-verbose)))
             (idx (car pair))
             (test-file (cadr pair))
             (cached (%cache-check test-file cache-force))
            ) ;
        (if cached
          (%parallel-cached-result idx total test-file)
          (let* ((command (%test-command test-file))
                 (cmd (car command))
                 (context (cdr command))
                ) ;
            (let ((res
                    (catch #t
                      (lambda ()
                        (run-either cmd
                          :cwd     (car context)
                          :stdin   'null
                          :stdout  'capture
                          :stderr  'capture
                          :timeout tmo
                        ) ;run-either
                      ) ;lambda
                      (lambda args #f)
                    ) ;catch
                  ) ;res
                 ) ;
              (%parallel-result idx total res test-file tmo cache-force verbose?)
            ) ;let
          ) ;let*
        ) ;if
      ) ;let*
    ) ;define

    (define (run-tests-parallel test-files jobs . maybe-verbose)
      (let* ((verbose? (and (pair? maybe-verbose) (car maybe-verbose)))
             (total (length test-files))
             (exe (executable))
             (tmo (%test-timeout-seconds))
             (cache-force (test-cache-force?))
             (vec (%build-indexed-vec test-files))
             (run-one-test (lambda (pair) (%run-one-parallel-test pair total tmo cache-force verbose?))
             ) ;run-one-test
             (raw-results (vector-par-map run-one-test vec jobs))
            ) ;
        (let ((n-cached (%count-cached-results (vector->list raw-results))))
          (let loop
            ((i 0))
            (when (< i n-cached)
              (cached-count-bump!)
              (loop (+ i 1))
            ) ;when
          ) ;let
        ) ;let
        (vector->list
          (vector-map (lambda (r) (cons (car r) (cadr r))) raw-results)
        ) ;vector->list
      ) ;let*
    ) ;define

    (define (%parallel-cached-result idx total test-file)
      (list test-file 0 "cached")
    ) ;define

    (define (%process-exit-code res)
      (if (either-left? res)
        (let ((c (process-error-code (to-left res))))
          (if (integer? c) c -1)
        ) ;let
        0
      ) ;if
    ) ;define

    (define (%captured-stdout res)
      (if (either-left? res) (process-error-stdout (to-left res)) "")
    ) ;define

    (define (%captured-stderr res)
      (if (either-left? res) (process-error-stderr (to-left res)) "")
    ) ;define

    (define (%parallel-result . args)
      (let* ((p5 (>= (length args) 5))
             (prefix (if p5
                       (%progress-prefix (car args) (cadr args) (cadddr args))
                       (string-append "  " (cadr args) " ... ")
                     ) ;if
             ) ;prefix
             (res (if p5 (caddr args) (car args)))
             (test-file (if p5 (cadddr args) (cadr args)))
             (tmo (if p5 (car (cddddr args)) (caddr args)))
             (force-flag
               (if (and p5 (> (length args) 5)) (list-ref args 5) #f)
             ) ;force-flag
             (verbose?
               (if (and p5 (> (length args) 6)) (list-ref args 6) #f)
             ) ;verbose?
            ) ;
        (catch #t
          (lambda () (%parallel-result% prefix res test-file tmo force-flag verbose?))
          (lambda err-args
            (display (show #f
                       prefix
                       (as-red "FAIL")
                       " (report error: "
                       (object->string (car err-args))
                       ")\n"
                     ) ;show
            ) ;display
            (flush-output-port (current-output-port))
            (list test-file -1 "")
          ) ;lambda
        ) ;catch
      ) ;let*
    ) ;define

    (define (%parallel-result% prefix res test-file tmo . opts)
      (let ((force-flag (if (pair? opts) (car opts) #f))
            (verbose?
              (if (and (pair? opts) (> (length opts) 1)) (cadr opts) #f)
            ) ;verbose?
           ) ;
        (if (either-right? res)
          (begin
            (display (show #f prefix (as-green "PASS") "\n"))
            (flush-output-port (current-output-port))
            (%cache-record test-file 0 force-flag)
            (list test-file 0 "")
          ) ;begin
          (let ((code (%process-exit-code res)))
            (%report-test-failure prefix
              tmo
              code
              (%captured-stdout res)
              (%captured-stderr res)
              verbose?
              (%test-rerun-line test-file)
            ) ;%report-test-failure
            (%cache-record test-file code force-flag)
            (list test-file code "")
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
