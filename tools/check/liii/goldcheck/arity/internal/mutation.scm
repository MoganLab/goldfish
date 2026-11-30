;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
(define-library (liii goldcheck arity internal mutation)
  (import (scheme base) (liii goldcheck arity internal signature))
  (export %suppress-mutations)
  (begin
    ;; Collect assignments visible outside this expression. For unfamiliar
    ;; syntax, keep potential assignments rather than trust a stale signature.
    (define (%targets-in forms)
      (if (pair? forms) (append (%targets (car forms)) (%targets-in (cdr forms))) '())
    ) ;define
    (define (%without targets names)
      (cond ((null? targets) '())
            ((memq (car targets) names) (%without (cdr targets) names))
            (else (cons (car targets) (%without (cdr targets) names)))
      ) ;cond
    ) ;define
    (define (%let-targets head bindings body)
      (if (null? bindings)
        (%targets-in body)
        (let ((first (car bindings)))
          (if (eq? head 'let*)
            (append (%targets-in (cdr first))
              (%without (%let-targets head (cdr bindings) body) (list (car first)))
            ) ;append
            (let ((names (map car bindings)) (inits (%targets-in (map cadr bindings))))
              (append (if (eq? head 'letrec) (%without inits names) inits)
                (%without (%targets-in body) names)
              ) ;append
            ) ;let
          ) ;if
        ) ;let
      ) ;if
    ) ;define
    (define (%bindings? forms)
      (or (null? forms)
        (and (pair? forms)
          (list? (car forms))
          (= (length (car forms)) 2)
          (symbol? (caar forms))
          (%bindings? (cdr forms))
        ) ;and
      ) ;or
    ) ;define
    (define (%targets form)
      (if (not (pair? form))
        '()
        (let ((head (car form)) (args (cdr form)))
          (cond ((eq? head 'quote) '())
                ((and (eq? head 'set!) (pair? args) (symbol? (car args)))
                 (cons (car args) (%targets-in (cdr args)))
                ) ;
                ((and (memq head '(lambda define define*)) (pair? args))
                 (let* ((target (car args))
                        (formals (if (eq? head 'lambda) target (and (pair? target) (cdr target))))
                        (names (if (eq? head 'define*) (%star-formals-names formals) (%formals-names formals))
                        ) ;names
                       ) ;
                   ;; Default expressions can refer to outer bindings.
                   (append (%targets-in formals)
                     (%without (%targets-in (cdr args)) (or names '()))
                   ) ;append
                 ) ;let*
                ) ;
                ((and (memq head '(let let* letrec)) (pair? args) (%bindings? (car args)))
                 (%let-targets head (car args) (cdr args))
                ) ;
                (else (%targets-in form))
          ) ;cond
        ) ;let
      ) ;if
    ) ;define
    (define (%suppress-mutations bindings forms)
      (let ((names (%targets-in forms)))
        (map
          (lambda (binding)
            (if (memq (car binding) names) (cons (car binding) 'mutated) binding)
          ) ;lambda
          bindings
        ) ;map
      ) ;let
    ) ;define
  ) ;begin
) ;define-library
