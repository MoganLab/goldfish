;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;;

(define-library (liii goldcheck unused-import)
  (import (scheme base)
    (liii goldcheck config)
    (liii goldcheck path)
    (liii goldcheck unused-import internal scan)
  ) ;import
  (export check-unused-import %check-file-rule-unused-import)
  (begin
    (define (check-unused-import file . maybe-roots)
      (apply %scan-unused-import (cons file maybe-roots))
    ) ;define

    (define (%check-file-rule-unused-import file cfg acc)
      (if
        (and cfg
          (check-rule-enabled? cfg "unused-import")
          (not (file-excluded? file (check-rule-excludes cfg "unused-import")))
        ) ;and
        (append acc (check-unused-import file))
        acc
      ) ;if
    ) ;define
  ) ;begin
) ;define-library
