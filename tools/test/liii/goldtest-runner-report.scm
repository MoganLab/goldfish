;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;

(define-library (liii goldtest-runner-report)
  (import (scheme base)
    (scheme file)
    (liii os)
    (liii list)
    (liii string)
    (liii format base)
    (liii format color)
  ) ;import
  (export display-fail-log cleanup-log failed-test-files display-summary
    cached-count-bump! cached-count-reset! %dump-captured-tail
    %report-test-failure %count-cached-results %shorten-home %runnable-line
    %rerun-test-path %progress-prefix %print-progress-marker %build-indexed-vec
  ) ;export
  (begin

    (define *cached-count* 0)

    (define (cached-count-reset!)
      (set! *cached-count* 0)
    ) ;define

    (define (cached-count-bump!)
      (set! *cached-count* (+ *cached-count* 1))
    ) ;define

    (define (display-fail-log tmp-log)
      (when (file-exists? tmp-log)
        (let ((port (open-input-file tmp-log)))
          (let loop
            ()
            (let ((line (read-line port)))
              (unless (eof-object? line)
                (display (string-append "    " line "\n"))
                (loop)
              ) ;unless
            ) ;let
          ) ;let
          (close-input-port port)
          (delete-file tmp-log)
        ) ;let
      ) ;when
    ) ;define

    (define (cleanup-log tmp-log)
      (when (file-exists? tmp-log)
        (delete-file tmp-log)
      ) ;when
    ) ;define

    (define (failed-test-files test-results)
      (map car
        (filter
          (lambda (test-result) (not (zero? (cdr test-result))))
          test-results
        ) ;filter
      ) ;map
    ) ;define

    (define (display-summary test-results)
      (let* ((total (length test-results))
             (passed
               (count (lambda (x) (zero? (cdr x))) test-results)
             ) ;passed
             (failed-files (failed-test-files test-results))
             (failed (- total passed))
            ) ;
        (newline)
        (display "=== Summary ===")
        (newline)
        (display (string-append "  Total:  " (number->string total)))
        (newline)
        (if (> *cached-count* 0)
          (show #t
            "  "
            (as-green "Passed: " (number->string passed))
            " ("
            (number->string *cached-count*)
            " cached)\n"
          ) ;show
          (show #t "  " (as-green "Passed: " (number->string passed)) "\n")
        ) ;if
        (when (> failed 0)
          (show #t "  " (as-red "Failed: " (number->string failed)) "\n")
          (display "  Failed Test Files:")
          (newline)
          (for-each (lambda (test-file) (display (string-append "    " test-file)) (newline))
            failed-files
          ) ;for-each
        ) ;when
        failed
      ) ;let*
    ) ;define

    (define (%count-cached-results raw-results)
      (count
        (lambda (r)
          (and (pair? r) (= (length r) 3) (equal? (caddr r) "cached") (zero? (cadr r)))
        ) ;lambda
        raw-results
      ) ;count
    ) ;define

    (define (%report-test-failure . args)
      (let* ((n (length args))
             (verbose? (and (>= n 6) (list-ref args 5)))
             (rerun (and (>= n 6) (list-ref args 6)))
             (base (if (>= n 6) (take args 5) args))
             (p5 (= (length base) 5))
             (prefix (if p5 (car base) ""))
             (tmo (if p5 (cadr base) (car base)))
             (code (if p5 (caddr base) (cadr base)))
             (out (if p5 (cadddr base) (caddr base)))
             (err (if p5 (car (cddddr base)) (cadddr base)))
             (reason
               (cond ((= code -1) (string-append " (timeout " (number->string tmo) "s, killed)\n"))
                     ((= code -2) (string-append " (spawn failed)\n"))
                     (else (string-append " exit-code=" (number->string code) "\n"))
               ) ;cond
             ) ;reason
            ) ;
        (display (show #f prefix (as-red "FAIL") reason))
        (%dump-captured-tail "stdout" out verbose? rerun)
        (%dump-captured-tail "stderr" err verbose? rerun)
        (flush-output-port (current-output-port))
      ) ;let*
    ) ;define

    (define (%dump-captured-tail label text . opts)
      (let ((verbose? (and (pair? opts) (car opts)))
            (rerun
              (if (and (pair? opts) (> (length opts) 1)) (cadr opts) #f)
            ) ;rerun
           ) ;
        (when (and (string? text) (> (string-length text) 0))
          (let* ((lines (reverse (string-split text "\n")))
                 (limit (if verbose? 0 20))
                 (acc
                   (let loop
                     ((rest lines) (acc '()) (n 0))
                     (if (or (not (pair? rest)) (and (> limit 0) (>= n limit)))
                       acc
                       (loop (cdr rest) (cons (car rest) acc) (+ n 1))
                     ) ;if
                   ) ;let
                 ) ;acc
                ) ;
            (display (string-append "    -- "
                       label
                       " (last "
                       (number->string (length acc))
                       " lines) --"
                     ) ;string-append
            ) ;display
            (newline)
            (for-each (lambda (l) (display "    ") (display l) (newline)) acc)
            (when (and rerun (not verbose?) (> (length lines) (length acc)))
              (display "    (output truncated; rerun to see all lines: ")
              (display rerun)
              (display ")")
              (newline)
            ) ;when
          ) ;let*
        ) ;when
      ) ;let
    ) ;define

    (define (%shorten-home path)
      (let ((home (getenv "HOME")))
        (if
          (and home
            (> (string-length home) 0)
            (or (string=? path home) (string-starts? path (string-append home "/")))
          ) ;and
          (string-append "~" (substring path (string-length home)))
          path
        ) ;if
      ) ;let
    ) ;define

    (define (%runnable-line cwd cmd)
      (if (and (string? cwd) (> (string-length cwd) 0))
        (string-append "cd " (%shorten-home cwd) " && " cmd)
        cmd
      ) ;if
    ) ;define

    (define (%rerun-test-path project-root cwd run-file fallback)
      (let* ((cwd-norm (string-replace (string-trim-right cwd #\/) "\\" "/"))
             (prefix (string-append project-root "/"))
            ) ;
        (if (and (string-starts? cwd-norm prefix)
              (> (string-length cwd-norm) (string-length prefix))
            ) ;and
          (string-append (substring cwd-norm (string-length prefix)) "/" run-file)
          fallback
        ) ;if
      ) ;let*
    ) ;define

    (define (%progress-prefix idx total test-file)
      (string-append "  ["
        (number->string (+ idx 1))
        "/"
        (number->string total)
        "] "
        test-file
        " ... "
      ) ;string-append
    ) ;define

    (define (%print-progress-marker idx total test-file)
      (display (%progress-prefix idx total test-file))
      (flush-output-port (current-output-port))
    ) ;define

    (define (%build-indexed-vec test-files)
      (list->vector
        (let loop
          ((i 0) (rest test-files))
          (if (null? rest) '() (cons (list i (car rest)) (loop (+ i 1) (cdr rest))))
        ) ;let
      ) ;list->vector
    ) ;define

  ) ;begin
) ;define-library
