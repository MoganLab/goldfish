;; select-wakeup
;; select 丢失唤醒与并发竞争回归测试：close、异步消息在 select 探测/登记窗口内
;; 到达时必须被立即接收，不能睡到超时返回 timeout。
;;
;; 语法
;; ----
;; (select ((chan-recv! ch v) body ...) ... (timeout ms body ...))
;; (select ((chan-send! ch expr) body ...) ... (timeout ms body ...))
;;
;; 参数
;; ----
;; ch : channel
;; 被 select 监听的通道（缓冲或无缓冲）。
;; ms : integer?
;; 超时毫秒数，作为测试护栏；正常路径不应触发超时。
;;
;; 返回值
;; ----
;; any
;; select 命中分支的返回值。测试护栏 2000ms 远大于投递延迟（毫秒级），
;; 因此 timeout 返回即代表确定的丢失唤醒。
(import (liii check) (liii go))

(check-set-mode! 'report-failed)

(define wakeup-dummy-chans
  (let loop
    ((i 0) (acc '()))
    (if (= i 160) acc (loop (+ i 1) (cons (make-chan 1) acc)))
  ) ;let
) ;define

(define (wakeup-close-worker cmd-ch ack-ch)
  ;; worker 会话中只能调用本闭包内联定义的函数与已 import 库的导出函数，
  ;; 因此自旋延迟逻辑直接内联在 worker 闭包体内，不引用脚本顶层辅助函数。
  (let loop
    ()
    (let ((job (chan-recv! cmd-ch)))
      (cond ((eq? job 'stop) (chan-send! ack-ch 'exited 5000))
            (else
              (let ((target (car job)) (work (cdr job)))
                (let spin
                  ((i 0) (acc 0))
                  (if (< i work) (spin (+ i 1) (+ acc i)) 'done)
                ) ;let
                (chan-close! target)
                (chan-send! ack-ch 'done 5000)
                (loop)
              ) ;let
            ) ;else
      ) ;cond
    ) ;let
  ) ;let
) ;define

(define wakeup-probe-close
  (lambda (target)
    (let ((ds wakeup-dummy-chans))
      (select
       ((chan-recv! (list-ref ds 0) v) 'd)
       ((chan-recv! (list-ref ds 1) v) 'd)
       ((chan-recv! (list-ref ds 2) v) 'd)
       ((chan-recv! (list-ref ds 3) v) 'd)
       ((chan-recv! (list-ref ds 4) v) 'd)
       ((chan-recv! (list-ref ds 5) v) 'd)
       ((chan-recv! (list-ref ds 6) v) 'd)
       ((chan-recv! (list-ref ds 7) v) 'd)
       ((chan-recv! (list-ref ds 8) v) 'd)
       ((chan-recv! (list-ref ds 9) v) 'd)
       ((chan-recv! (list-ref ds 10) v) 'd)
       ((chan-recv! (list-ref ds 11) v) 'd)
       ((chan-recv! (list-ref ds 12) v) 'd)
       ((chan-recv! (list-ref ds 13) v) 'd)
       ((chan-recv! (list-ref ds 14) v) 'd)
       ((chan-recv! (list-ref ds 15) v) 'd)
       ((chan-recv! (list-ref ds 16) v) 'd)
       ((chan-recv! (list-ref ds 17) v) 'd)
       ((chan-recv! (list-ref ds 18) v) 'd)
       ((chan-recv! (list-ref ds 19) v) 'd)
       ((chan-recv! (list-ref ds 20) v) 'd)
       ((chan-recv! (list-ref ds 21) v) 'd)
       ((chan-recv! (list-ref ds 22) v) 'd)
       ((chan-recv! (list-ref ds 23) v) 'd)
       ((chan-recv! (list-ref ds 24) v) 'd)
       ((chan-recv! (list-ref ds 25) v) 'd)
       ((chan-recv! (list-ref ds 26) v) 'd)
       ((chan-recv! (list-ref ds 27) v) 'd)
       ((chan-recv! (list-ref ds 28) v) 'd)
       ((chan-recv! (list-ref ds 29) v) 'd)
       ((chan-recv! (list-ref ds 30) v) 'd)
       ((chan-recv! (list-ref ds 31) v) 'd)
       ((chan-recv! (list-ref ds 32) v) 'd)
       ((chan-recv! (list-ref ds 33) v) 'd)
       ((chan-recv! (list-ref ds 34) v) 'd)
       ((chan-recv! (list-ref ds 35) v) 'd)
       ((chan-recv! (list-ref ds 36) v) 'd)
       ((chan-recv! (list-ref ds 37) v) 'd)
       ((chan-recv! (list-ref ds 38) v) 'd)
       ((chan-recv! (list-ref ds 39) v) 'd)
       ((chan-recv! (list-ref ds 40) v) 'd)
       ((chan-recv! (list-ref ds 41) v) 'd)
       ((chan-recv! (list-ref ds 42) v) 'd)
       ((chan-recv! (list-ref ds 43) v) 'd)
       ((chan-recv! (list-ref ds 44) v) 'd)
       ((chan-recv! (list-ref ds 45) v) 'd)
       ((chan-recv! (list-ref ds 46) v) 'd)
       ((chan-recv! (list-ref ds 47) v) 'd)
       ((chan-recv! (list-ref ds 48) v) 'd)
       ((chan-recv! (list-ref ds 49) v) 'd)
       ((chan-recv! (list-ref ds 50) v) 'd)
       ((chan-recv! (list-ref ds 51) v) 'd)
       ((chan-recv! (list-ref ds 52) v) 'd)
       ((chan-recv! (list-ref ds 53) v) 'd)
       ((chan-recv! (list-ref ds 54) v) 'd)
       ((chan-recv! (list-ref ds 55) v) 'd)
       ((chan-recv! (list-ref ds 56) v) 'd)
       ((chan-recv! (list-ref ds 57) v) 'd)
       ((chan-recv! (list-ref ds 58) v) 'd)
       ((chan-recv! (list-ref ds 59) v) 'd)
       ((chan-recv! (list-ref ds 60) v) 'd)
       ((chan-recv! (list-ref ds 61) v) 'd)
       ((chan-recv! (list-ref ds 62) v) 'd)
       ((chan-recv! (list-ref ds 63) v) 'd)
       ((chan-recv! (list-ref ds 64) v) 'd)
       ((chan-recv! (list-ref ds 65) v) 'd)
       ((chan-recv! (list-ref ds 66) v) 'd)
       ((chan-recv! (list-ref ds 67) v) 'd)
       ((chan-recv! (list-ref ds 68) v) 'd)
       ((chan-recv! (list-ref ds 69) v) 'd)
       ((chan-recv! (list-ref ds 70) v) 'd)
       ((chan-recv! (list-ref ds 71) v) 'd)
       ((chan-recv! (list-ref ds 72) v) 'd)
       ((chan-recv! (list-ref ds 73) v) 'd)
       ((chan-recv! (list-ref ds 74) v) 'd)
       ((chan-recv! (list-ref ds 75) v) 'd)
       ((chan-recv! (list-ref ds 76) v) 'd)
       ((chan-recv! (list-ref ds 77) v) 'd)
       ((chan-recv! (list-ref ds 78) v) 'd)
       ((chan-recv! (list-ref ds 79) v) 'd)
       ((chan-recv! (list-ref ds 80) v) 'd)
       ((chan-recv! (list-ref ds 81) v) 'd)
       ((chan-recv! (list-ref ds 82) v) 'd)
       ((chan-recv! (list-ref ds 83) v) 'd)
       ((chan-recv! (list-ref ds 84) v) 'd)
       ((chan-recv! (list-ref ds 85) v) 'd)
       ((chan-recv! (list-ref ds 86) v) 'd)
       ((chan-recv! (list-ref ds 87) v) 'd)
       ((chan-recv! (list-ref ds 88) v) 'd)
       ((chan-recv! (list-ref ds 89) v) 'd)
       ((chan-recv! (list-ref ds 90) v) 'd)
       ((chan-recv! (list-ref ds 91) v) 'd)
       ((chan-recv! (list-ref ds 92) v) 'd)
       ((chan-recv! (list-ref ds 93) v) 'd)
       ((chan-recv! (list-ref ds 94) v) 'd)
       ((chan-recv! (list-ref ds 95) v) 'd)
       ((chan-recv! (list-ref ds 96) v) 'd)
       ((chan-recv! (list-ref ds 97) v) 'd)
       ((chan-recv! (list-ref ds 98) v) 'd)
       ((chan-recv! (list-ref ds 99) v) 'd)
       ((chan-recv! (list-ref ds 100) v) 'd)
       ((chan-recv! (list-ref ds 101) v) 'd)
       ((chan-recv! (list-ref ds 102) v) 'd)
       ((chan-recv! (list-ref ds 103) v) 'd)
       ((chan-recv! (list-ref ds 104) v) 'd)
       ((chan-recv! (list-ref ds 105) v) 'd)
       ((chan-recv! (list-ref ds 106) v) 'd)
       ((chan-recv! (list-ref ds 107) v) 'd)
       ((chan-recv! (list-ref ds 108) v) 'd)
       ((chan-recv! (list-ref ds 109) v) 'd)
       ((chan-recv! (list-ref ds 110) v) 'd)
       ((chan-recv! (list-ref ds 111) v) 'd)
       ((chan-recv! (list-ref ds 112) v) 'd)
       ((chan-recv! (list-ref ds 113) v) 'd)
       ((chan-recv! (list-ref ds 114) v) 'd)
       ((chan-recv! (list-ref ds 115) v) 'd)
       ((chan-recv! (list-ref ds 116) v) 'd)
       ((chan-recv! (list-ref ds 117) v) 'd)
       ((chan-recv! (list-ref ds 118) v) 'd)
       ((chan-recv! (list-ref ds 119) v) 'd)
       ((chan-recv! (list-ref ds 120) v) 'd)
       ((chan-recv! (list-ref ds 121) v) 'd)
       ((chan-recv! (list-ref ds 122) v) 'd)
       ((chan-recv! (list-ref ds 123) v) 'd)
       ((chan-recv! (list-ref ds 124) v) 'd)
       ((chan-recv! (list-ref ds 125) v) 'd)
       ((chan-recv! (list-ref ds 126) v) 'd)
       ((chan-recv! (list-ref ds 127) v) 'd)
       ((chan-recv! (list-ref ds 128) v) 'd)
       ((chan-recv! (list-ref ds 129) v) 'd)
       ((chan-recv! (list-ref ds 130) v) 'd)
       ((chan-recv! (list-ref ds 131) v) 'd)
       ((chan-recv! (list-ref ds 132) v) 'd)
       ((chan-recv! (list-ref ds 133) v) 'd)
       ((chan-recv! (list-ref ds 134) v) 'd)
       ((chan-recv! (list-ref ds 135) v) 'd)
       ((chan-recv! (list-ref ds 136) v) 'd)
       ((chan-recv! (list-ref ds 137) v) 'd)
       ((chan-recv! (list-ref ds 138) v) 'd)
       ((chan-recv! (list-ref ds 139) v) 'd)
       ((chan-recv! (list-ref ds 140) v) 'd)
       ((chan-recv! (list-ref ds 141) v) 'd)
       ((chan-recv! (list-ref ds 142) v) 'd)
       ((chan-recv! (list-ref ds 143) v) 'd)
       ((chan-recv! (list-ref ds 144) v) 'd)
       ((chan-recv! (list-ref ds 145) v) 'd)
       ((chan-recv! (list-ref ds 146) v) 'd)
       ((chan-recv! (list-ref ds 147) v) 'd)
       ((chan-recv! (list-ref ds 148) v) 'd)
       ((chan-recv! (list-ref ds 149) v) 'd)
       ((chan-recv! (list-ref ds 150) v) 'd)
       ((chan-recv! (list-ref ds 151) v) 'd)
       ((chan-recv! (list-ref ds 152) v) 'd)
       ((chan-recv! (list-ref ds 153) v) 'd)
       ((chan-recv! (list-ref ds 154) v) 'd)
       ((chan-recv! (list-ref ds 155) v) 'd)
       ((chan-recv! (list-ref ds 156) v) 'd)
       ((chan-recv! (list-ref ds 157) v) 'd)
       ((chan-recv! (list-ref ds 158) v) 'd)
       ((chan-recv! (list-ref ds 159) v) 'd)
       ((chan-recv! target v) (if (eof-object? v) 'eof 'other))
       (timeout 2000 'timeout)
      ) ;select
    ) ;let
  ) ;lambda
) ;define

(let ((cmd-ch (make-chan 16)) (ack-ch (make-chan 16)) (missed '()))
  (go (wakeup-close-worker cmd-ch ack-ch))
  (let ((warm (make-chan 1)))
    (chan-send! cmd-ch (cons warm 0) 5000)
    (chan-recv! ack-ch 5000)
  ) ;let
  (let loop
    ((k 0))
    (when (< k 120)
      (let ((target (make-chan 1)) (work (modulo (* k 7919) 120000)))
        (chan-send! cmd-ch (cons target work) 5000)
        (let ((r (wakeup-probe-close target)))
          (chan-recv! ack-ch 5000)
          (when (not (eq? r 'eof))
            (set! missed (cons k missed))
          ) ;when
        ) ;let
      ) ;let
      (loop (+ k 1))
    ) ;when
  ) ;let
  (chan-send! cmd-ch 'stop)
  (check (chan-recv! ack-ch 5000) => 'exited)
  (check missed => '())
) ;let

(define (delayed-msg-send ch)
  (g_msleep 20)
  (chan-send! ch '(hello wakeup) 5000)
) ;define

(let ((ch (make-chan 1)))
  (go (delayed-msg-send ch))
  (check (select ((chan-recv! ch v) v)
                 (timeout 3000 'timeout)
         ) ;select
    =>
    '(hello wakeup)
  ) ;check
) ;let

(define (seq-sender ch n)
  (let loop
    ((i 0))
    (when (< i n)
      (chan-send! ch i 5000)
      (loop (+ i 1))
    ) ;when
  ) ;let
) ;define

(define (count-of x ls)
  (cond ((null? ls) 0)
        ((= (car ls) x) (+ 1 (count-of x (cdr ls))))
        (else (count-of x (cdr ls)))
  ) ;cond
) ;define

(let ((ch-a (make-chan 32)) (ch-b (make-chan 32)))
  (go (seq-sender ch-a 50))
  (go (seq-sender ch-b 50))
  (let loop
    ((got '()) (n 0))
    (if (< n 100)
      (let ((v (select ((chan-recv! ch-a v) v)
                       ((chan-recv! ch-b v) v)
                       (timeout 3000 'timeout)
               ) ;select
            ) ;v
           ) ;
        (loop (cons v got) (+ n 1))
      ) ;let
      (let check-each
        ((bad 0) (i 0))
        (if (< i 50)
          (check-each (if (= (count-of i got) 2) bad (+ bad 1)) (+ i 1))
          (check bad => 0)
        ) ;if
      ) ;let
    ) ;if
  ) ;let
) ;let

(check-report)
