(define-record-type <entry> (make-entry) entry?)
(set! make-entry list)
(car (make-entry))
