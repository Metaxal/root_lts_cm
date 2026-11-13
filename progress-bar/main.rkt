#lang racket/base
#| Copyright 2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.|#

(require racket/format
         racket/match
         racket/sequence
         racket/stream
         define2/struct2
         define2)

(provide (rename-out [make-progress-bar* make-progress-bar])
         clear-progress-bar
         update-progress-bar!
         make-bar-string
         ms->seconds-string
         in-progress
         (struct-out progress-bar))

;; Formats a ratio like " 5/10 ( 50.0%)" with fixed width matching `total`.
(define (format-ratio n total)
  (define width (+ 1 (inexact->exact (floor (log (max 1 total) 10)))))
  (format "~a/~a (~a%)"
          (~a n     #:min-width width #:align 'right)
          (~a total #:min-width width #:align 'right)
          (~r (if (= total 0) 100.0 (/ (* 100 n) total)) #:precision '(= 1) #:min-width 5)))

;; delay-ms : delay in milliseconds between the updates. If delay-ms hasn't elapsed since the last
;;   update, the update is skipped (and the displayed line is not changed). This prevents flooding
;;   the terminal with update requests.
(struct2 progress-bar (total
                       delay-ms
                       bar-length
                       ratio?
                       eta?
                       start-ms
                       [n #:mutable]
                       [last-update-ms #:mutable]
                       [n-updates #:mutable]
                       [last-str-len #:mutable]))

;; if bar-length = 0, the bar is not displayed
(define (make-progress-bar* #:! total #:? [delay-ms 10] #:? [bar-length 20] #:? [ratio? #true] #:? [eta? #true])
  (define now-ms (current-milliseconds))
  (progress-bar/kw #:total total
                     #:delay-ms delay-ms
                     #:bar-length bar-length
                     #:ratio? ratio?
                     #:eta? eta?
                     #:start-ms now-ms
                     #:n 0
                     #:last-update-ms now-ms
                     #:n-updates 0
                     #:last-str-len 0))

;; force? : If not #f, the update is applied independently of `delay-ms`.
(define (update-progress-bar! pg #:? [force? #f] #:? [pre ""] #:? [post ""] #:? [increment 1] #:n [new-n #f])
  (match-define (progress-bar total delay-ms bar-length ratio? eta? start-ms n last-update-ms n-updates last-str-len) pg)

  (unless new-n (set! new-n (+ n increment)))
  (define ms (current-milliseconds))
  (when (or force? (>= ms (+ last-update-ms delay-ms)))
    (define elapsed (- ms start-ms))
    (define str
      (string-append
       pre
       (if ratio? (format-ratio new-n total) "")
       (if (> bar-length 0) (make-bar-string #:total total #:n new-n #:bar-length bar-length) "")
       (if eta? (make-ETA-string #:total total #:n new-n #:elapsed-ms elapsed) "")
       post))

    (display (string-append "\r"
                            (make-string last-str-len #\space) ; erase previous string
                            "\r"
                            str))
    (flush-output)
    (set-progress-bar-n-updates! pg (+ n-updates 1))
    (set-progress-bar-last-str-len! pg (string-length str))
    (set-progress-bar-last-update-ms! pg (current-milliseconds))) ; new time, in case printing is slow
  (set-progress-bar-n! pg new-n))

(define (clear-progress-bar pg)
  (display (string-append "\r" ; return to beginning of line
                          (make-string (progress-bar-last-str-len pg) #\space) ; erase previous string
                          "\r"))) ; return to beginning of line

(define (ms->seconds-string ms)
  (if (rational? ms)
      (~r (* 0.001 ms) #:precision '(= 1))
      (~a ms)))

(define (make-ETA-string #:! total #:! n #:! elapsed-ms)
  (define ett ; estimated total time
    (if (and (> n 0) (> total 0))
        (* total (/ elapsed-ms n))
        "?"))
  (define eta ; estimated time to arrival
    (if (and (> n 0) (> total 0))
        (max 0 (- (* total (/ elapsed-ms n)) elapsed-ms))
        "?"))
  (format "~as / ~as (eta: ~as)"
          (ms->seconds-string elapsed-ms)
          (ms->seconds-string ett)
          (ms->seconds-string eta)))

(define bars #("" "▏" "▎" "▍" "▌" "▋" "▊" "▉" "█"))

(define (make-bar-string #:! total #:! n #:! bar-length)
  (cond
    [(<= total 0)
     (string-append "▕" (make-string bar-length #\space) "▏")]
    [else
     (define clamped-n (min (max n 0) total))
     (define-values (n-full rm) (quotient/remainder (* clamped-n bar-length) total))
     (define rm-str (vector-ref bars (quotient (* rm (vector-length bars)) total)))
     (string-append "▕" ; sticks to the right
                    (make-string n-full #\█)
                    rm-str
                    (make-string (- bar-length n-full (string-length rm-str)) #\space)
                    "▏" ; sticks to the left, more accurate reading than with "]"
                    )]))


;; Wraps around a sequence for `for` and friends.
;; Notice: May prevent some `for` optimizations.
;; If querying the sequence length is too expensive, it can also be provided with the #:length keyword.
(define (in-progress seq
                     #:length [len #false]
                     #:? [delay-ms 10]
                     #:? [bar-length 20]
                     #:? [ratio? #true]
                     #:? [eta? #true]
                     #:? [pre ""]
                     #:? [post ""]
                     #:? [clear-after? #true])
  (make-do-sequence
   (λ ()
     ;; We calculate the length eagerly.
     ;; Note: This forces the sequence if it is lazy, and fails if infinite.
     (define total (or len (sequence-length seq)))
     (define pg (make-progress-bar* #:total total
                                    #:delay-ms delay-ms
                                    #:bar-length bar-length
                                    #:ratio? ratio?
                                    #:eta? eta?))

     (initiate-sequence
      #:pos->element (λ (pos)
                       (update-progress-bar! pg #:pre pre #:post post)
                       (stream-first pos))
      #:next-pos stream-rest
      #:init-pos (sequence->stream seq)
      #:continue-with-pos? (λ (pos)
                             (define stop? (stream-empty? pos))
                             (when stop?
                               (cond [clear-after? (clear-progress-bar pg)]
                                     [else
                                      (update-progress-bar! pg #:increment 0 #:force? #true
                                                            #:pre pre #:post post)
                                      (newline)]))
                             (not stop?))))))

(module+ main
  (for ([_i (in-progress (in-range 10000))])
    (sleep 0.0005))
  (sleep 1))

(module+ test
  (require rackunit)

  ;; Test format-ratio
  (check-equal? (format-ratio 5 10) " 5/10 ( 50.0%)")
  (check-equal? (format-ratio 5 0) "5/0 (100.0%)")
  (check-equal? (format-ratio 11 10) "11/10 (110.0%)")

  ;; Test make-bar-string
  (check-equal? (make-bar-string #:total 10 #:n 5 #:bar-length 20) "▕██████████          ▏")
  (check-equal? (make-bar-string #:total 0 #:n 5 #:bar-length 20) "▕                    ▏")
  (check-equal? (make-bar-string #:total 10 #:n 15 #:bar-length 20) "▕████████████████████▏")

  ;; Test make-ETA-string
  (check-equal? (make-ETA-string #:total 10 #:n 5 #:elapsed-ms 1000) "1.0s / 2.0s (eta: 1.0s)")
  (check-equal? (make-ETA-string #:total 0 #:n 5 #:elapsed-ms 1000) "1.0s / ?s (eta: ?s)")
  (check-equal? (make-ETA-string #:total 10 #:n 15 #:elapsed-ms 1000) "1.0s / 0.7s (eta: 0.0s)"))
