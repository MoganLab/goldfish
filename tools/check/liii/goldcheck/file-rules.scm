;;
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
;; WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
;; License for the specific language governing permissions and limitations
;; under the License.
;;

;; 单文件规则分派辅助：把启用判断 + exclude 过滤 + 规则检查封装为
;; check-file-rule-* 过程，供 goldcheck.scm 的 check-file 线性串联。

(define-library (liii goldcheck file-rules)
  (import (scheme base)
    (liii goldcheck config)
    (liii goldcheck path)
    (liii goldcheck rules)
    (liii goldcheck layer)
    (liii goldcheck no-glue)
    (liii goldcheck no-comment)
    (liii goldcheck type-hint)
    (liii goldcheck unit-test)
  ) ;import
  (export %check-file-rule-layer %check-file-rule-no-comment
    %check-file-rule-no-glue %check-file-rule-unit-test
    %check-file-rule-type-hint
  ) ;export
  (begin

    (define (%check-file-rule-layer file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "layer-order")
          (not (file-excluded? file-path (check-rule-excludes cfg "layer-order")))
        ) ;and
        (append acc (check-layer-order file-path cfg))
        acc
      ) ;if
    ) ;define

    (define (%check-file-rule-no-comment file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "no-comment")
          (not (file-excluded? file-path (check-rule-excludes cfg "no-comment")))
          (source-file? file-path)
        ) ;and
        (append acc (check-no-comment file-path))
        acc
      ) ;if
    ) ;define

    (define (%check-file-rule-no-glue file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "no-glue")
          (not (file-excluded? file-path (check-rule-excludes cfg "no-glue")))
        ) ;and
        (append acc (check-no-glue file-path))
        acc
      ) ;if
    ) ;define

    (define (%check-file-rule-unit-test file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "unit-test")
          (not (file-excluded? file-path (check-rule-excludes cfg "unit-test")))
          (unit-test-file? file-path)
        ) ;and
        (append acc (check-unit-test file-path))
        acc
      ) ;if
    ) ;define

    (define (%check-file-rule-type-hint file-path cfg acc)
      (if
        (and (check-rule-enabled? cfg "type-hint")
          (not (file-excluded? file-path (check-rule-excludes cfg "type-hint")))
        ) ;and
        (append acc (check-type-hint-file file-path))
        acc
      ) ;if
    ) ;define

  ) ;begin
) ;define-library
