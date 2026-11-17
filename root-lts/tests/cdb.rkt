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

(require racket/file
         racket/fixnum
         racket/unsafe/ops
         racket/flonum
         shm/shm-flvector
         shm/fasl
         "../cdb.rkt"
         "../assoc-logger.rkt"
         "../root-lts.rkt")


(module+ test
  (require rackunit)
  (parameterize ([current-assoc-logger #f])
    (define cdb (make-empty-CDB 4 #:lnBtrain 9.9 #:βw-depth 0.5))
    (check-equal? 1 (matrix-n-cols (CDB-rerooter-matrix cdb)))
    (check-equal? 4 (matrix-n-cols (CDB-policy-matrix cdb)))
    (check-false (CDB-n-mutex-sets cdb))
    (extend-CDB! cdb (vector)) ; no worker(?)
    (check-false (CDB-n-mutex-sets cdb))
    (extend-CDB! cdb (vector (vector) (vector))) ; 2 workers, none found a solution
    (check-false (CDB-n-mutex-sets cdb))

    (extend-CDB! cdb (vector (vector) ; first worker got nothing
                             (vector (fxvector 3) ; second worker found at least 1 solution
                                     (fxvector 2 3)
                                     (fxvector 1 3 4))
                             (vector (fxvector 3 5) ; third worker found same contexts + 1
                                     (fxvector 2 3)
                                     (fxvector 1 3 4))))
    (check-equal? 3 (CDB-n-mutex-sets cdb))
    (check-equal? 7 (CDB-n-rows cdb))
    (check-equal? 7 (matrix-n-rows (CDB-rerooter-matrix cdb)))
    (check-equal? 7 (matrix-n-rows (CDB-policy-matrix cdb)))
    (check-equal? 1 (matrix-n-cols (CDB-rerooter-matrix cdb)))
    (check-equal? 4 (matrix-n-cols (CDB-policy-matrix cdb)))
    ;; The workers found just 1 more context
    (extend-CDB! cdb (vector (vector) ; first worker got nothing
                             (vector (fxvector 6) ; second worker found at least 1 solution
                                     (fxvector 2 3)
                                     (fxvector 1 3 4))))
    (check-equal? 3 (CDB-n-mutex-sets cdb))
    (check-equal? 8 (CDB-n-rows cdb))
    (check-equal? 8 (matrix-n-rows (CDB-rerooter-matrix cdb)))
    (check-equal? 8 (matrix-n-rows (CDB-policy-matrix cdb)))
    (check-equal? 1 (matrix-n-cols (CDB-rerooter-matrix cdb)))
    (check-equal? 4 (matrix-n-cols (CDB-policy-matrix cdb)))

    (close-CDB cdb))

  ;::::::::::;
  ;:: Bias ::;
  ;::::::::::;
  (let ([ε-mix 0.001]
        [n-actions 4]
        [lnBtrain (log 10000.0)]
        [βw-depth 0.5])
    (define cdb (make-empty-CDB n-actions #:lnBtrain lnBtrain #:βw-depth βw-depth))
    (extend-CDB! cdb (vector (vector (fxvector 3))))
    (define (collect-contexts domain-state search-node collect!)
      (collect! 3))
    (define state 'domain-state)
    (define search-nd
      (make-mock-node #:state state #:last-action #f #:depth 3 #:step 5))
    (define predictor
      (CDB-predictor #:collect-contexts collect-contexts
                     #:cdb cdb
                     #:policy-ε-mix ε-mix))

    (let ()
      (define-values (p-acts log-ut) (predictor state search-nd))
      (define d (node-depth search-nd))
      (check-= log-ut
               (- 0.0 lnBtrain (* βw-depth (log d)))
               1e-9)
      (check-within p-acts
                    (flvector 0.25 0.25 0.25 0.25)
                    1e-5))

    (define wmat (CDB-rerooter-matrix cdb))
    (matrix-set! wmat #;row 0 #;col 0 #;v 1.)
    (define πmat (CDB-policy-matrix cdb))
    (matrix-set! πmat #;row 0 #;col 0 #;v 1.)
    (matrix-set! πmat #;row 0 #;col 1 #;v -1.)
    (matrix-set! πmat #;row 0 #;col 2 #;v 1.)
    (matrix-set! πmat #;row 0 #;col 3 #;v 1.)

    (let ()
      (define-values (p-acts log-ut) (predictor state search-nd))
      (define d (node-depth search-nd))
      (check-= log-ut
               (- 1.0 lnBtrain (* βw-depth (log d)))
               1e-9)
      (define (mixε x)
        (+ (* x (- 1. ε-mix))
           (/ ε-mix n-actions)))
      (define πi (mixε (/ (exp 1.)
                          (+ (* 3 (exp 1.)) (exp -1.)))))
      (define π-i (mixε (/ (exp -1.)
                           (+ (* 3 (exp 1.))
                              (exp -1.)))))
      (check-within p-acts
                    (flvector πi π-i πi πi)
                    1e-5))

    (close-CDB cdb))

  ;:::::::::::::::::;
  ;:: Save & Load ::;
  ;:::::::::::::::::;
  (let ()
    ;; Both lnBtrain and βw-depth must be finite reals
    (check-exn exn:fail? (λ () (make-empty-CDB 4 #:lnBtrain +nan.0 #:βw-depth 0.5)))
    (check-exn exn:fail? (λ () (make-empty-CDB 4 #:lnBtrain 9.9 #:βw-depth +inf.0)))

    ;; 5-field CDB round-trip
    (define tmp-cdb-file (make-temporary-file "test-cdb-~a.cdb" #f (current-directory)))
    (define cdb (make-empty-CDB 4 #:lnBtrain 8.25 #:βw-depth 0.12345))
    (save-CDB cdb tmp-cdb-file #:exists 'replace)
    (close-CDB cdb)
    (define loaded (load-CDB tmp-cdb-file))
    (check-pred CDB? loaded)
    (check-equal? (CDB-policy-n-cols loaded) 4)
    (check-equal? (CDB-lnBtrain loaded) 8.25)
    (check-equal? (CDB-βw-depth loaded) 0.12345)
    (close-CDB loaded)

    ;; Backward-compatible loading of 4-field CDB (without lnBtrain) defaults lnBtrain to 9.9
    (define tmp-legacy-file (make-temporary-file "test-legacy-~a.cdb" #f (current-directory)))
    (define legacy-cdb
      (make-prefab-struct '(CDB #(0 3))
                          #f
                          (matrix 0 1 (make-shm-flvector 0))
                          (matrix 0 4 (make-shm-flvector 0))
                          0.25))
    (fast-save legacy-cdb tmp-legacy-file #:exists 'replace)
    (close-shm-flvector (matrix-vec (vector-ref (struct->vector legacy-cdb) 2)))
    (close-shm-flvector (matrix-vec (vector-ref (struct->vector legacy-cdb) 3)))
    (define loaded-legacy (load-CDB tmp-legacy-file))
    (check-pred CDB? loaded-legacy)
    (check-equal? (CDB-lnBtrain loaded-legacy) 9.9)
    (check-equal? (CDB-βw-depth loaded-legacy) 0.25)
    (close-CDB loaded-legacy)

    ;; Test error when file does not contain a CDB struct
    (define tmp-bad-file (make-temporary-file "test-bad-~a.cdb" #f (current-directory)))
    (fast-save '(not a cdb) tmp-bad-file #:exists 'replace)
    (check-exn #rx"does not contain a recognized CDB struct"
               (λ ()
                 (parameterize ([current-error-port (open-output-string)])
                   (load-CDB tmp-bad-file))))
    (delete-file tmp-cdb-file)
    (delete-file tmp-legacy-file)
    (delete-file tmp-bad-file))

  ;:::::::::::::::::::::::::::;
  ;:: Context Shape Mismatch ::;
  ;:::::::::::::::::::::::::::;
  (let ()
    (define cdb (make-empty-CDB 4 #:lnBtrain 9.9 #:βw-depth 0.5))
    ;; Populate CDB with 3 mutex sets
    (extend-CDB! cdb (vector (vector (fxvector 1) (fxvector 2) (fxvector 3))))
    (check-equal? (CDB-n-mutex-sets cdb) 3)

    ;; Test error in ctxs->rows! when passed 2 contexts instead of 3
    (define rows (make-flvector 2 0.))
    (check-exn #rx"Context shape mismatch: the CDB has 3 mutex sets, but the current context collector produced 2"
               (λ () (ctxs->rows! cdb (flvector 10.0 20.0) rows)))
    ;; Test error when rows flvector is shorter than mutex-dicts-len
    (check-exn #rx"rows flvector length"
               (λ () (ctxs->rows! cdb (flvector 1.0 2.0 3.0) (make-flvector 2 0.))))

    ;; Test error in extend-CDB! when passed worker solutions with 2 mutex sets instead of 3
    (check-exn #rx"Context shape mismatch: the CDB has 3 mutex sets, but worker solutions contain 2"
               (λ () (extend-CDB! cdb (vector (vector (fxvector 10) (fxvector 20))))))

    ;; Test CDB-predictor catches variable context counts and >= 2^53 / < 0 contexts
    (define nd0 (make-mock-node #:state 's #:last-action #f #:depth 0))
    (let ([call-n 0])
      (define pred-fewer
        (CDB-predictor #:collect-contexts (λ (_s _nd col!)
                                            (set! call-n (+ call-n 1))
                                            (col! 1) (col! 2)
                                            (when (= call-n 1) (col! 3)))
                       #:cdb cdb
                       #:policy-ε-mix 0.001))
      (pred-fewer 's nd0)
      (check-exn #rx"emitted 2 contexts, expected 3" (λ () (pred-fewer 's nd0))))
    (let ([call-n 0])
      (define pred-more
        (CDB-predictor #:collect-contexts (λ (_s _nd col!)
                                            (set! call-n (+ call-n 1))
                                            (col! 1) (col! 2) (col! 3)
                                            (when (> call-n 1) (col! 4)))
                       #:cdb cdb
                       #:policy-ε-mix 0.001))
      (pred-more 's nd0)
      (check-exn #rx"Invalid context" (λ () (pred-more 's nd0))))
    (check-exn #rx"Invalid context"
               (λ ()
                 ((CDB-predictor #:collect-contexts (λ (_s _nd col!) (col! -1) (col! 2) (col! 3))
                                 #:cdb cdb
                                 #:policy-ε-mix 0.001)
                  's nd0)))
    (check-exn #rx"Invalid context"
               (λ ()
                 ((CDB-predictor #:collect-contexts (λ (_s _nd col!) (col! (expt 2 53)) (col! 2) (col! 3))
                                 #:cdb cdb
                                 #:policy-ε-mix 0.001)
                  's nd0)))

    (close-CDB cdb)
    ;; Using a closed CDB must raise a clean Racket error instead of segfaulting C:
    (check-exn #rx"closed" (λ () (ctxs->rows! cdb (flvector 1.0 2.0 3.0) (make-flvector 3 0.)))))

  ;::::::::::::::::::::::;
  ;:: Telescoping test ::;
  ;::::::::::::::::::::::;
  (require racket/sequence
           racket/list)
  (let ()
    (define n-cols 10)
    (define n-rows 30)
    (define selected-rows (apply flvector (map exact->inexact (shuffle (range n-rows)))))
    (define βmatrix (make-shm-flvector (* n-rows n-cols)))
    (for* ([row (in-range n-rows)]
           [col (in-range n-cols)])
      (define i (+ col (* row n-cols)))
      ;; Telescoping
      (define βci (- (log (+ 1 (* (+ col 1) (/ (+ row 1) n-rows))))
                     (log (+ 1 (* (+ col 1) (/ row n-rows))))))
      (shm-flvector-set! βmatrix i βci))
    (define ps0
      ;; The telescoping quantities give the following distribution:
      (build-list n-cols (λ (c) (/ (+ 2. c)
                                   (* n-cols .5 (+ n-cols 3))))))
    (define ps (matrix-softmax (matrix n-rows n-cols βmatrix) selected-rows))
    (check-within (sequence->list ps) ps0 0.000001)
    (close-shm-flvector βmatrix))

  ;::::::::::::::::::::::::::::::::::::::::::::::::::::::;
  ;:: Functional Equivalence: C vs Racket ctxs->rows! ::;
  ;::::::::::::::::::::::::::::::::::::::::::::::::::::::;
  (parameterize ([current-assoc-logger #f])
    (define n-mds 16)
    (define cdb (make-empty-CDB 4 #:lnBtrain (log 10000.0) #:βw-depth 0.5))
    (define rows-c-fl (make-flvector n-mds -1.))
    (define rows-rkt  (make-flvector n-mds -1.))

    ;; 1. Empty CDB
    (check-equal? (ctxs->rows!        cdb (make-flvector n-mds 42.) rows-c-fl) 0)
    (check-equal? (racket-ctxs->rows! cdb (make-flvector n-mds 42.) rows-rkt)  0)

    (define (random-53bit-key)
      (fx+ (random (fxlshift 1 30))
           (fxlshift (random (fxlshift 1 23)) 30)))

    ;; 2. Multiple extend-CDB! rounds (causing multiple shm-fxhash rehashes and cache invalidations)
    (define known-keys (build-vector n-mds (λ _ '())))
    (for ([round (in-range 4)])
      (define n-keys-this-round (* (+ round 1) 25))
      (define sol-ctxs
        (for/vector #:length n-mds ([m (in-range n-mds)])
          (define ks
            (for/list ([j (in-range n-keys-this-round)])
              (if (zero? (random 4))
                  j ; small keys (0, 1, ...)
                  (random-53bit-key)))) ; full 53-bit keys
          (vector-set! known-keys m (append ks (vector-ref known-keys m)))
          (apply fxvector ks)))
      (extend-CDB! cdb (vector sol-ctxs))

      ;; Query 200 random context vectors mixing hits and misses after each extension round
      (for ([q (in-range 200)])
        (define ctxs-flv (make-flvector n-mds 0.))
        (for ([m (in-range n-mds)])
          (define m-keys (vector-ref known-keys m))
          (define k
            (cond
              [(= q 0) (car m-keys)] ; all hits
              [(= q 1) (random-53bit-key)] ; mostly/all misses
              [(zero? (random 2)) (list-ref m-keys (random (length m-keys)))]
              [else (random-53bit-key)]))
          (unsafe-flvector-set! ctxs-flv m (fx->fl k)))

        (define n-c-fl (ctxs->rows!        cdb ctxs-flv rows-c-fl))
        (define n-rkt  (racket-ctxs->rows! cdb ctxs-flv rows-rkt))

        (check-equal? n-c-fl n-rkt)
        (check-equal? (for/list ([i (in-range n-rkt)]) (flvector-ref rows-c-fl i))
                      (for/list ([i (in-range n-rkt)]) (flvector-ref rows-rkt i)))))

    ;; 3. Verify CDB-predictor with ctx-callback preserves exact 53-bit fxvector contexts
    (define test-ctxs-fxv
      (for/fxvector #:length n-mds ([m (in-range n-mds)])
        (if (even? m)
            (car (vector-ref known-keys m))
            (random-53bit-key))))
    (define test-ctxs-flv
      (for/flvector #:length n-mds ([k (in-fxvector test-ctxs-fxv)])
        (fx->fl k)))
    (define callback-called? #f)
    (define-ctx-callback (cb #:ctxs ctxs
                             #:rows rows
                             #:n-selected-rows n-selected-rows
                             #:domain-state _domain-state
                             #:nd _nd
                             #:p-acts _p-acts
                             #:log-ut _log-ut)
      (set! callback-called? #t)
      (check-pred fxvector? ctxs)
      (check-equal? ctxs test-ctxs-fxv)
      (define expected-n (racket-ctxs->rows! cdb test-ctxs-flv rows-rkt))
      (check-equal? n-selected-rows expected-n)
      (check-equal? (for/list ([i (in-range expected-n)]) (flvector-ref rows i))
                    (for/list ([i (in-range expected-n)]) (flvector-ref rows-rkt i))))
    (define pred
      (CDB-predictor #:collect-contexts (λ (_st _nd collect!)
                                          (for ([k (in-fxvector test-ctxs-fxv)])
                                            (collect! k)))
                     #:cdb cdb
                     #:policy-ε-mix 0.01
                     #:ctx-callback cb))
    (define dummy-nd (make-mock-node #:state 's #:last-action #f #:depth 0))
    (pred 's dummy-nd)
    (check-true callback-called?)

    (close-CDB cdb))

  ;:::::::::::::::::::::::::::::::::::::;
  ;:: C sum_rows and add_to_rows FFI ::;
  ;:::::::::::::::::::::::::::::::::::::;
  (require "../softmax-ffi.rkt"
           racket/port
           ffi/unsafe)
  (let ()
    (define sflv (make-shm-flvector 5))
    (for ([i (in-range 5)] [v (in-list '(1.5 -2.0 3.25 4.0 -0.5))])
      (shm-flvector-set! sflv i v))
    (define rows (flvector 0.0 2.0 4.0 2.0))
    (define out (flvector 0.0))
    (check-equal? (sum_rows (shm-flvector-ptr sflv) 5 (flvector->cpointer rows) 4 (flvector->cpointer out)) 0)
    (check-equal? (flvector-ref out 0) (+ 1.5 3.25 -0.5 3.25))
    (check-equal? (add_to_rows (shm-flvector-ptr sflv) 5 (flvector->cpointer rows) 4 0.5) 0)
    (check-equal? (for/list ([i (in-range 5)]) (shm-flvector-ref sflv i))
                  '(2.0 -2.0 4.25 4.0 0.0))
    ;; Out-of-bounds row index returns error code 1
    (define bad-rows (flvector 5.0))
    (parameterize ([current-error-port (open-output-nowhere)]) ; C prints error on stderr
      (check-equal? (sum_rows (shm-flvector-ptr sflv) 5 (flvector->cpointer bad-rows) 1 (flvector->cpointer out)) 1)
      (check-equal? (add_to_rows (shm-flvector-ptr sflv) 5 (flvector->cpointer bad-rows) 1 1.0) 1))
    (close-shm-flvector sflv))

  )
