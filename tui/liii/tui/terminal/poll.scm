;;
;; Copyright (c) 2025 Mario Zechner
;; Copyright (C) 2026 The Goldfish Scheme Authors
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.
;;
(define-library (liii tui terminal poll)
  (export terminal-poll-key terminal-paste-mode? terminal-set-paste-mode!
    %poll-console-key %resolve-ansi-bytes %resolve-utf8-bytes %map-extended-key
    %map-standard-key %poll-mouse-feed %poll-mouse-reset!
    terminal-drain-mouse-events
  ) ;export
  (import (scheme base)
    (liii error)
    (liii list)
    (liii os)
    (liii string)
    (liii unicode)
    (liii date-time)
    (liii tui terminal protocol)
    (liii tui terminal virtual)
    (liii tui terminal key-map)
    (liii tui keys parser)
    (liii tui keys table)
    (liii tui mouse)
  ) ;import
  (begin

    (define %paste-start "\x1b;[200~")
    (define %paste-end "\x1b;[201~")
    (define %paste-mode? #f)
    (define %pending-keys '())

    (define (terminal-paste-mode?)
      %paste-mode?
    ) ;define

    (define (terminal-set-paste-mode! enabled?)
      (set! %paste-mode? (and enabled? #t))
      %paste-mode?
    ) ;define

    (define (%wrap-paste text)
      (string-append %paste-start text %paste-end)
    ) ;define

    (define (%bytes-start-with? bytes prefix)
      (let loop
        ((bs bytes) (ps prefix))
        (cond ((null? ps) #t)
              ((null? bs) #f)
              ((= (car bs) (car ps)) (loop (cdr bs) (cdr ps)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (%rev-ends-with? rev-bytes expect)
      (let loop
        ((rs rev-bytes) (es expect))
        (cond ((null? es) #t)
              ((null? rs) #f)
              ((= (car rs) (car es)) (loop (cdr rs) (cdr es)))
              (else #f)
        ) ;cond
      ) ;let
    ) ;define

    (define (%escape-bytes-complete? bytes)
      (cond ((%meta-escape-prefix? bytes) (%meta-escape-complete? bytes))
            ((< (length bytes) 2) #f)
            ((= (cadr bytes) 91) (and (> (length bytes) 2) (%csi-final-byte? (last bytes))))
            ((= (cadr bytes) 79) (> (length bytes) 2))
            (else #t)
      ) ;cond
    ) ;define

    (define (%read-escape-bytes)
      (let loop
        ((bytes (list 27)))
        (if (console-kbhit? 10)
          (let ((b (console-getch)))
            (if (and b (exact-integer? b))
              (let ((bytes (append bytes (list b))))
                (if (%escape-bytes-complete? bytes) bytes (loop bytes))
              ) ;let
              bytes
            ) ;if
          ) ;let
          bytes
        ) ;if
      ) ;let
    ) ;define

    (define (%read-bracketed-paste initial-bytes)
      (let loop
        ((acc (reverse initial-bytes)))
        (if (%rev-ends-with? acc '(126 49 48 50 91 27))
          (%wrap-paste
            (or (%resolve-utf8-bytes (reverse (drop acc 6))) "")
          ) ;%wrap-paste
          (if (console-kbhit? 50)
            (let ((b (console-getch)))
              (if (and b (exact-integer? b))
                (loop (cons b acc))
                (%wrap-paste (or (%resolve-utf8-bytes (reverse acc)) ""))
              ) ;if
            ) ;let
            (%wrap-paste (or (%resolve-utf8-bytes (reverse acc)) ""))
          ) ;if
        ) ;if
      ) ;let
    ) ;define

    (define (%pending-push! key)
      (when key
        (set! %pending-keys (cons key %pending-keys))
      ) ;when
    ) ;define

    (define (%finish-paste-burst acc)
      (%wrap-paste (string-join (reverse acc) ""))
    ) ;define

    (define (%read-paste-burst first)
      (let loop
        ((acc (list first)))
        (if (console-kbhit? 10)
          (let ((c (console-getch)))
            (cond
             ((not (and c (exact-integer? c))) (%finish-paste-burst acc))
             ((= c 13) (loop (cons "\r" acc)))
             ((= c 10) (loop (cons "\n" acc)))
             ((= c 9) (loop (cons "\t" acc)))
             ((= c 27) (%pending-push! (%poll-escape-key)) (%finish-paste-burst acc))
             ((and (os-windows?) (or (= c 0) (= c 224)))
              (let ((ext (console-getch)))
                (when (and ext (exact-integer? ext))
                  (%pending-push! (%map-extended-key ext))
                ) ;when
              ) ;let
              (%finish-paste-burst acc)
             ) ;
             ((>= c 194)
              (let ((n (utf8-sequence-length c)))
                (if n
                  (let ((ch (%poll-utf8-char c n)))
                    (loop (if ch (cons ch acc) acc))
                  ) ;let
                  (loop acc)
                ) ;if
              ) ;let
             ) ;
             ((>= c 32) (loop (cons (string (integer->char c)) acc)))
             (else (%pending-push! (%map-standard-key c)) (%finish-paste-burst acc))
            ) ;cond
          ) ;let
          (%finish-paste-burst acc)
        ) ;if
      ) ;let
    ) ;define

    (define %mouse-press-state #f)

    (define (%synthesize-click ev)
      (let ((t (mouse-event-type ev)))
        (cond ((eq? t 'press) (set! %mouse-press-state ev) ev)
              ((eq? t 'release)
               (let* ((p %mouse-press-state)
                      (click? (and p
                                (eq? (mouse-event-button p) (mouse-event-button ev))
                                (= (mouse-event-x p) (mouse-event-x ev))
                                (= (mouse-event-y p) (mouse-event-y ev))
                              ) ;and
                      ) ;click?
                     ) ;
                 (set! %mouse-press-state #f)
                 (if click?
                   (make-mouse-event 'click
                     (mouse-event-button ev)
                     (mouse-event-x ev)
                     (mouse-event-y ev)
                     (mouse-event-shift? ev)
                     (mouse-event-ctrl? ev)
                     (mouse-event-alt? ev)
                     (mouse-event-time ev)
                   ) ;make-mouse-event
                   ev
                 ) ;if
               ) ;let*
              ) ;
              (else ev)
        ) ;cond
      ) ;let
    ) ;define

    (define (%resolve-ansi-bytes byte-list)
      (if (null? byte-list)
        #f
        (if (<= (length byte-list) 1)
          'escape
          (let* ((bv (apply bytevector byte-list))
                 (str (utf8->string bv))
                 (k (parse-key str))
                 (ev (or k (parse-mouse-event str (current-monotonic-millis))))
                ) ;
            (if (mouse-event? ev) (%synthesize-click ev) ev)
          ) ;let*
        ) ;if
      ) ;if
    ) ;define

    (define (%poll-mouse-feed byte-list)
      (%resolve-ansi-bytes byte-list)
    ) ;define

    (define (%poll-mouse-reset!)
      (set! %mouse-press-state #f)
    ) ;define

    (define (%resolve-utf8-bytes byte-list)
      (if (null? byte-list)
        #f
        (catch #t
          (lambda () (utf8->string (apply bytevector byte-list)))
          (lambda args #f)
        ) ;catch
      ) ;if
    ) ;define

    (define (%read-continuation-byte)
      (if (console-kbhit? 20)
        (let ((b (console-getch)))
          (if (and b (exact-integer? b) (>= b 128) (<= b 191)) b #f)
        ) ;let
        #f
      ) ;if
    ) ;define

    (define (%poll-utf8-char first-byte total-len)
      (let loop
        ((count (- total-len 1)) (acc (list first-byte)))
        (if (= count 0)
          (%resolve-utf8-bytes (reverse acc))
          (let ((b (%read-continuation-byte)))
            (if b (loop (- count 1) (cons b acc)) #f)
          ) ;let
        ) ;if
      ) ;let
    ) ;define

    (define (%poll-escape-key)
      (if (not (console-kbhit? 25))
        'escape
        (let ((bytes (%read-escape-bytes)))
          (if (and %paste-mode? (%bytes-start-with? bytes (list 27 91 50 48 48 126)))
            (%read-bracketed-paste (drop bytes 6))
            (%resolve-ansi-bytes bytes)
          ) ;if
        ) ;let
      ) ;if
    ) ;define

    (define (%poll-console-key)
      (if (pair? %pending-keys)
        (let ((key (car %pending-keys)))
          (set! %pending-keys (cdr %pending-keys))
          key
        ) ;let
        (if (console-kbhit?)
          (let ((c (console-getch)))
            (let ((key
                    (cond
                     ((not (and c (exact-integer? c))) #f)
                     ((and (os-windows?) (or (= c 0) (= c 224)))
                      (let ((ext (console-getch)))
                        (if (and ext (exact-integer? ext)) (%map-extended-key ext) #f)
                      ) ;let
                     ) ;
                     ((= c 27) (%poll-escape-key))
                     ((>= c 194)
                      (let ((seq-len (utf8-sequence-length c)))
                        (if seq-len (%poll-utf8-char c seq-len) (%map-standard-key c))
                      ) ;let
                     ) ;
                     (else (%map-standard-key c))
                    ) ;cond
                  ) ;key
                 ) ;
              (if
                (and %paste-mode?
                  (or (eq? key 'enter)
                    (and (string? key)
                      (not (and (>= (string-length key) 6) (string=? (substring key 0 6) %paste-start))
                      ) ;not
                    ) ;and
                  ) ;or
                  (console-kbhit? 5)
                ) ;and
                (%read-paste-burst (if (eq? key 'enter) "\r" key))
                key
              ) ;if
            ) ;let
          ) ;let
          #f
        ) ;if
      ) ;if
    ) ;define

    (define (terminal-poll-key . args)
      (let ((term (if (null? args) #f (car args))))
        (cond ((not term) (%poll-console-key))
              ((virtual-terminal? term) (virtual-terminal-pop-key! term))
              ((terminal? term) (%poll-console-key))
              (else (type-error "terminal-poll-key: expected a terminal or #f"))
        ) ;cond
      ) ;let
    ) ;define

    (define (%unshift-key! term key)
      (if (and term (virtual-terminal? term))
        (virtual-terminal-unshift-key! term key)
        (%pending-push! key)
      ) ;if
    ) ;define

    (define (terminal-drain-mouse-events . args)
      (let ((term (if (null? args) #f (car args))))
        (if
          (and term (not (or (virtual-terminal? term) (terminal? term))))
          (type-error "terminal-drain-mouse-events: expected a terminal or #f")
          (let loop
            ((acc '()))
            (let ((k (terminal-poll-key term)))
              (cond ((not k) (reverse acc))
                    ((mouse-event? k) (loop (cons k acc)))
                    (else (%unshift-key! term k) (reverse acc))
              ) ;cond
            ) ;let
          ) ;let
        ) ;if
      ) ;let
    ) ;define

  ) ;begin
) ;define-library
