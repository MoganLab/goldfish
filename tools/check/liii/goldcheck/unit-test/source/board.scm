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

(define-library (liii goldcheck unit-test source board)
  (import (scheme base)
    (liii path)
    (liii string)
    (liii list)
    (liii gfproject config)
    (liii goldcheck path)
    (liii goldcheck unit-test source parse)
  ) ;import
  (export find-base-for-source-path candidate-source-paths)
  (begin

    (define board-roots '("goldfish" "r7rs" "library"))

    (define board-markers '("/goldfish/" "/r7rs/" "/library/"))

    (define (find-last-board-marker norm pos)
      (let loop
        ((pos pos) (last-found -1))
        (let ((best -1))
          (for-each
            (lambda (marker)
              (let ((idx (string-index-of norm marker pos)))
                (if (and idx (> idx best)) (set! best idx))
              ) ;let
            ) ;lambda
            board-markers
          ) ;for-each
          (if (> best last-found)
            (loop (+ best 1) best)
            (if (= last-found -1) #f last-found)
          ) ;if
        ) ;let
      ) ;let
    ) ;define

    (define (find-base-for-source-path source-path)
      (let* ((actual (resolve-repo-file source-path)) (norm (normalize-sep actual)))
        (let loop
          ((pos 0) (last-found #f))
          (let ((idx (find-last-board-marker norm pos)))
            (if idx
              (loop (+ idx 1) idx)
              (if last-found
                (substring norm 0 last-found)
                (let ((repo (gfproject-root)))
                  (if repo repo "")
                ) ;let
              ) ;if
            ) ;if
          ) ;let
        ) ;let
      ) ;let*
    ) ;define

    (define (candidate-source-paths base-dir spec)
      (let ((rel-scm (lib-spec->relative-source-path spec)))
        (map resolve-repo-file
          (append
            (map (lambda (root) (path->string (path-join base-dir root rel-scm)))
              board-roots
            ) ;map
            (map (lambda (root) (string-append root "/" rel-scm)) board-roots)
          ) ;append
        ) ;map
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
