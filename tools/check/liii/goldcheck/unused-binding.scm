;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;;

(define-library (liii goldcheck unused-binding)
  (import (scheme base)
    (liii goldcheck config)
    (liii goldcheck path)
    (liii goldcheck unused-binding internal scan)
  ) ;import
  (export check-unused-binding %check-file-rule-unused-binding)
  (begin
    (define (check-unused-binding file)
      (%scan-unused-binding file)
    ) ;define

    (define (%check-file-rule-unused-binding file cfg acc)
      (if
        (and cfg
          (check-rule-enabled? cfg "unused-binding")
          (not (file-excluded? file (check-rule-excludes cfg "unused-binding")))
        ) ;and
        (append acc (check-unused-binding file))
        acc
      ) ;if
    ) ;define
  ) ;begin
) ;define-library
