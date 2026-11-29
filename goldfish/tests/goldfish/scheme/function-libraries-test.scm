(import (liii check) (liii os) (liii path) (liii string))
(check-set-mode! 'report-failed)

(define (cleanup-function-libraries-fixture base-root)
  (let ((load-root (path-join base-root "goldfish"))
        (hidden-root (path-join base-root "hidden-goldfish"))
       ) ;
    (path-unlink (path-join load-root "liii" "nested" "sub.scm") #t)
    (when (path-dir? (path-join load-root "liii" "nested"))
      (path-rmdir (path-join load-root "liii" "nested"))
    ) ;when
    (path-unlink (path-join load-root "liii" "alpha.scm") #t)
    (path-unlink (path-join load-root "custom" "beta.scm") #t)
    (path-unlink (path-join load-root "srfi" "1.scm") #t)
    (path-unlink (path-join hidden-root "liii" "missing.scm") #t)
    (when (path-dir? (path-join load-root "liii"))
      (path-rmdir (path-join load-root "liii"))
    ) ;when
    (when (path-dir? (path-join load-root "custom"))
      (path-rmdir (path-join load-root "custom"))
    ) ;when
    (when (path-dir? (path-join load-root "srfi"))
      (path-rmdir (path-join load-root "srfi"))
    ) ;when
    (when (path-dir? (path-join hidden-root "liii"))
      (path-rmdir (path-join hidden-root "liii"))
    ) ;when
    (when (path-dir? hidden-root)
      (path-rmdir hidden-root)
    ) ;when
    (when (path-dir? load-root)
      (path-rmdir load-root)
    ) ;when
    (when (path-dir? base-root)
      (path-rmdir base-root)
    ) ;when
  ) ;let
) ;define
(let* ((base-root
         (path-join (path-temp-dir)
           (string-append "goldfish-function-libraries-" (number->string (getpid)))
         ) ;path-join
       ) ;base-root
       (load-root (path-join base-root "goldfish"))
       (hidden-root (path-join base-root "hidden-goldfish"))
       (liii-root (path-join load-root "liii"))
       (custom-root (path-join load-root "custom"))
       (srfi-root (path-join load-root "srfi"))
       (hidden-liii-root (path-join hidden-root "liii"))
       (old-load-path *load-path*)
      ) ;
  (cleanup-function-libraries-fixture base-root)
  (mkdir (path->string base-root))
  (mkdir (path->string load-root))
  (mkdir (path->string hidden-root))
  (mkdir (path->string liii-root))
  (mkdir (path->string (path-join liii-root "nested")))
  (mkdir (path->string custom-root))
  (mkdir (path->string srfi-root))
  (mkdir (path->string hidden-liii-root))
  (path-write-text (path-join liii-root "alpha.scm")
    "(define-library (liii alpha)\n  (export unique-func shared-func duplicate-func)\n  (import (scheme base))\n  (begin))\n"
  ) ;path-write-text
  (path-write-text (path-join liii-root "nested" "sub.scm")
    "(define-library (liii nested sub)\n  (export nested-func)\n  (import (scheme base))\n  (begin))\n"
  ) ;path-write-text
  (path-write-text (path-join custom-root "beta.scm")
    "(define-library (custom beta)\n  (export shared-func (rename beta-hidden renamed-func))\n  (import (scheme base))\n  (begin (define beta-hidden 1))\n)\n"
  ) ;path-write-text
  (path-write-text (path-join srfi-root "1.scm")
    "(define-library (srfi 1)\n  (export fold)\n  (import (scheme base))\n  (begin))\n"
  ) ;path-write-text
  (path-write-text (path-join hidden-liii-root "missing.scm")
    "(define-library (liii missing)\n  (export invisible-func)\n  (import (scheme base))\n  (begin))\n"
  ) ;path-write-text
  (dynamic-wind
    (lambda () (set! *load-path* (list (path->string load-root))))
    (lambda ()
      (check (g_function-libraries "unique-func") => '((liii alpha)))
      (check (g_function-libraries "nested-func") => '((liii nested sub)))
      (check (g_function-libraries "shared-func") => '((custom beta)
                                                       (liii alpha)))
      (check (g_function-libraries "fold") => '((srfi 1)))
      (check (g_function-libraries "renamed-func") => '((custom beta)))
      (check (g_function-libraries "invisible-func") => '())
      (check (g_function-libraries "missing-func") => '())
      (check (g_function-libraries "duplicate-func") => '((liii alpha)))
      (check-catch 'type-error (g_function-libraries 1))
    ) ;lambda
    (lambda ()
      (set! *load-path* old-load-path)
      (cleanup-function-libraries-fixture base-root)
    ) ;lambda
  ) ;dynamic-wind
) ;let*
(check-report)
