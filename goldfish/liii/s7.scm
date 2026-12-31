(define-library (liii s7)
  (export s7-ceiling s7-floor s7-truncate s7-round s7-min s7-max s7-modulo
    s7-lcm s7-make-hash-table s7-hash-table-set! s7-optimize s7-sqrt
    s7-numerator s7-denominator s7-rationalize s7-c-object?
  ) ;export
  (begin

    (define s7-ceiling s7-ceiling)
    (define s7-floor s7-floor)
    (define s7-truncate s7-truncate)
    (define s7-round s7-round)
    (define s7-min s7-min)
    (define s7-max s7-max)
    (define s7-modulo s7-modulo)
    (define s7-lcm s7-lcm)
    (define s7-numerator s7-numerator)
    (define s7-denominator s7-denominator)
    (define s7-rationalize rationalize)
    (define s7-make-hash-table s7-make-hash-table)
    (define s7-hash-table-set! s7-hash-table-set!)
    (define s7-optimize s7-optimize)
    (define s7-sqrt sqrt)
    (define s7-c-object? c-object?)

  ) ;begin
) ;define-library
