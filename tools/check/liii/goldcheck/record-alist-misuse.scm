;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;

(define-library (liii goldcheck record-alist-misuse)
  (import (scheme base)
    (liii goldcheck config)
    (liii goldcheck path)
    (liii goldcheck record-alist-misuse internal scan)
  ) ;import
  (export check-record-alist-misuse %check-file-rule-record-alist-misuse)
  (begin
    (define (check-record-alist-misuse file)
      (%scan-record-alist-misuse file)
    ) ;define

    (define (%check-file-rule-record-alist-misuse file cfg acc)
      (if
        (and cfg
          (check-rule-enabled? cfg "record-alist-misuse")
          (not (file-excluded? file (check-rule-excludes cfg "record-alist-misuse")))
        ) ;and
        (append acc (check-record-alist-misuse file))
        acc
      ) ;if
    ) ;define
  ) ;begin
) ;define-library
