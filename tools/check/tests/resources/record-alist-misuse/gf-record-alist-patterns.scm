(define-record-type <entry>
  (make-entry key value)
  entry?
  (key entry-key)
  (value entry-value set-entry-value!))
(define current (make-entry 'key 1))
(assoc 'key current)
(assq 'key (make-entry 'key 2))
(assv 'key current)
(car current)
(cdr (make-entry 'key 3))
(entry-key '((key . value)))
(define (local)
  (let ((item (make-entry 'local 4))) (car item)))
(define*-record-type <option>
  (make-option (value #f))
  option?
  (value option-value))
(option-value '((value . #t)))
