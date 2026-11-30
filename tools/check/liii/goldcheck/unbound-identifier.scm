;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck unbound-identifier)
  (import (scheme base)
    (liii goldcheck config)
    (liii goldcheck path)
    (liii goldcheck unbound-identifier internal check)
  ) ;import
  (export check-unbound-identifier %check-file-rule-unbound-identifier)
  (begin
    (define (check-unbound-identifier file . roots)
      (apply %check-unbound-identifier file roots)
    ) ;define

    (define (%check-file-rule-unbound-identifier file cfg acc)
      (if
        (and cfg
          (check-rule-enabled? cfg "unbound-identifier")
          (not (file-excluded? file (check-rule-excludes cfg "unbound-identifier")))
        ) ;and
        (append acc (check-unbound-identifier file))
        acc
      ) ;if
    ) ;define
  ) ;begin
) ;define-library
