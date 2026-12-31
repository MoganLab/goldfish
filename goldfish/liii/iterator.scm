(define-library (liii iterator)
  (export iterator? iterate make-iterator iterator-at-end?)
  (begin
    (define iterator? iterator?)
    (define iterate iterate)
    (define make-iterator make-iterator)
    (define iterator-at-end? iterator-at-end?)
  ) ;begin
) ;define-library
