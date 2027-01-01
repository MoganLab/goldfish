(unless (defined? 'texmacs-module)
  (set! (*s7* 'scheme-version) 'r7rs)
) ;unless

(set! (*s7* 'symbol-quote?) #t)

(set! *#readers*
  (cons
    (cons #\;
      (lambda (s)
        (let ((skipped (read)))
          (when (eof-object? skipped)
            (error 'read-error "#; datum comment: missing datum")
          ) ;when
          (values)
        ) ;let
      ) ;lambda
    ) ;cons
    *#readers*
  ) ;cons
) ;set!

(define (%gc-threshold-from-env name default)
  (let* ((raw (and (defined? 'g_get-environment-variable) (g_get-environment-variable name))
         ) ;raw
         (value (and (string? raw) (string->number raw)))
        ) ;
    (if (and (real? value) (> value 0.0) (<= value 1.0))
      (exact->inexact value)
      default
    ) ;if
  ) ;let*
) ;define

(set! (*s7* 'gc-resize-heap-fraction)
  (%gc-threshold-from-env "GOLDFISH_GC_RESIZE_HEAP_FRACTION" 0.15)
) ;set!
(set! (*s7* 'gc-resize-heap-by-4-fraction)
  (%gc-threshold-from-env "GOLDFISH_GC_RESIZE_HEAP_BY_4_FRACTION" 0.01)
) ;set!

(define (file-exists? path)
  (if (string? path)
    (if (not (g_access path 0))
      #f
      (if (g_access path 1)
        #t
        (error 'permission-error (string-append "No permission: " path))
      ) ;if
    ) ;if
    (error 'type-error "(file-exists? path): path should be string")
  ) ;if
) ;define

(define (delete-file path)
  (if (not (string? path))
    (error 'type-error "(delete-file path): path should be string")
    (if (not (file-exists? path))
      (error 'file-not-found-error (string-append path " does not exist"))
      (g_delete-file path)
    ) ;if
  ) ;if
) ;define

(define-record-type <error-object>
  (%make-error-object kind message irritants)
  error-object?
  (kind %error-object-kind)
  (message error-object-message)
  (irritants error-object-irritants)
) ;define-record-type

(define (codepoint->utf8 codepoint)
  (unless (integer? codepoint)
    (error 'type-error "codepoint->utf8: expected integer, got" codepoint)
  ) ;unless

  (when (or (< codepoint 0) (> codepoint 1114111))
    (error 'value-error "codepoint->utf8: codepoint out of Unicode range" codepoint)
  ) ;when

  ;; 代理区码点 U+D800..U+DFFF 不是合法的 Unicode 标量值，UTF-8 不应为其
  ;; 编码（utf8->codepoint-at 也会拒绝由此产生的序列）。
  (when (and (>= codepoint 55296) (<= codepoint 57343))
    (error 'value-error
      "codepoint->utf8: surrogate code points are not Unicode scalar values"
      codepoint
    ) ;error
  ) ;when

  (cond ((<= codepoint 127) (byte-vector codepoint))

        ((<= codepoint 2047)
         (let ((byte1 (logior 192 (logand (ash codepoint -6) 31)))
               (byte2 (logior 128 (logand codepoint 63)))
              ) ;
           (byte-vector byte1 byte2)
         ) ;let
        ) ;

        ((<= codepoint 65535)
         (let ((byte1 (logior 224 (logand (ash codepoint -12) 15)))
               (byte2 (logior 128 (logand (ash codepoint -6) 63)))
               (byte3 (logior 128 (logand codepoint 63)))
              ) ;
           (byte-vector byte1 byte2 byte3)
         ) ;let
        ) ;

        (else
          (let ((byte1 (logior 240 (logand (ash codepoint -18) 7)))
                (byte2 (logior 128 (logand (ash codepoint -12) 63)))
                (byte3 (logior 128 (logand (ash codepoint -6) 63)))
                (byte4 (logior 128 (logand codepoint 63)))
               ) ;
            (byte-vector byte1 byte2 byte3 byte4)
          ) ;let
        ) ;else
  ) ;cond
) ;define

(define (utf8->codepoint-at bv start)
  (unless (byte-vector? bv)
    (error 'type-error "utf8->codepoint-at: expected bytevector")
  ) ;unless

  (let ((len (length bv)))
    (when (>= start len)
      (error 'value-error "utf8->codepoint-at: start index past end of bytevector")
    ) ;when

    (let ((first-byte (byte-vector-ref bv start)))
      (cond ((<= first-byte 127) first-byte)

            ((<= 194 first-byte 223)
             (when (> (+ start 2) len)
               (error 'value-error "utf8->codepoint-at: incomplete 2-byte sequence")
             ) ;when
             (let ((byte2 (byte-vector-ref bv (+ start 1))))
               (unless (<= 128 byte2 191)
                 (error 'value-error "utf8->codepoint-at: invalid continuation byte")
               ) ;unless
               (logior (ash (logand first-byte 31) 6) (logand byte2 63))
             ) ;let
            ) ;

            ((<= 224 first-byte 239)
             (when (> (+ start 3) len)
               (error 'value-error "utf8->codepoint-at: incomplete 3-byte sequence")
             ) ;when
             (let ((byte2 (byte-vector-ref bv (+ start 1)))
                   (byte3 (byte-vector-ref bv (+ start 2)))
                  ) ;
               (unless (and (<= 128 byte2 191) (<= 128 byte3 191))
                 (error 'value-error "utf8->codepoint-at: invalid continuation byte")
               ) ;unless
               (let ((codepoint (logior (ash (logand first-byte 15) 12)
                                  (ash (logand byte2 63) 6)
                                  (logand byte3 63)
                                ) ;logior
                     ) ;codepoint
                    ) ;
                 (when (or (<= 55296 codepoint 57343)
                         (and (= first-byte 224) (< codepoint 2048))
                         (and (= first-byte 237) (>= codepoint 55296))
                       ) ;or
                   (error 'value-error "utf8->codepoint-at: invalid codepoint")
                 ) ;when
                 codepoint
               ) ;let
             ) ;let
            ) ;

            ((<= 240 first-byte 244)
             (when (> (+ start 4) len)
               (error 'value-error "utf8->codepoint-at: incomplete 4-byte sequence")
             ) ;when
             (let ((byte2 (byte-vector-ref bv (+ start 1)))
                   (byte3 (byte-vector-ref bv (+ start 2)))
                   (byte4 (byte-vector-ref bv (+ start 3)))
                  ) ;
               (unless (and (<= 128 byte2 191) (<= 128 byte3 191) (<= 128 byte4 191))
                 (error 'value-error "utf8->codepoint-at: invalid continuation byte")
               ) ;unless
               (let ((codepoint (logior (ash (logand first-byte 7) 18)
                                  (ash (logand byte2 63) 12)
                                  (ash (logand byte3 63) 6)
                                  (logand byte4 63)
                                ) ;logior
                     ) ;codepoint
                    ) ;
                 (when (or (< codepoint 65536)
                         (> codepoint 1114111)
                         (and (= first-byte 240) (< codepoint 65536))
                         (and (= first-byte 244) (> codepoint 1114111))
                       ) ;or
                   (error 'value-error "utf8->codepoint-at: invalid codepoint")
                 ) ;when
                 codepoint
               ) ;let
             ) ;let
            ) ;

            (else (error 'value-error "utf8->codepoint-at: invalid UTF-8 sequence"))
      ) ;cond
    ) ;let
  ) ;let
) ;define

(define (utf8-string . chars)
  ;; 由码点序列构造 UTF-8 字符串；等价于 (liii unicode) 的同名函数，
  ;; 实现下移至自举层，使 (scheme ...) 库不必依赖标准库。
  (let* ((parts
           (map
             (lambda (c)
               (if (char? c)
                 (codepoint->utf8 (char->integer c))
                 (error 'type-error "utf8-string: expected char" c)
               ) ;if
             ) ;lambda
             chars
           ) ;map
         ) ;parts
         (total
           (let loop
             ((rest parts) (n 0))
             (if (null? rest) n (loop (cdr rest) (+ n (length (car rest)))))
           ) ;let
         ) ;total
         (out (make-string total))
         (idx 0)
        ) ;
    (let fill
      ((rest parts))
      (if (null? rest)
        out
        (let ((bv (car rest)))
          (let inner
            ((i 0))
            (if (>= i (length bv))
              (fill (cdr rest))
              (begin
                (string-set! out idx (integer->char (byte-vector-ref bv i)))
                (set! idx (+ idx 1))
                (inner (+ i 1))
              ) ;begin
            ) ;if
          ) ;let
        ) ;let
      ) ;if
    ) ;let
  ) ;let*
) ;define

(load "scheme/syntax-rules.scm")
