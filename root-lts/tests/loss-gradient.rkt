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

(require rackunit
         racket/dict
         racket/fixnum
         racket/flonum
         racket/list
         shm/shm-flvector
         "../domain.rkt"
         "../flonum.rkt"
         "../root-lts.rkt"
         "../cdb.rkt"
         "../search-and-learn.rkt"
         define2)

;; Domain where state is the list of actions taken from root (in reverse order),
;; and every depth d in 0..4 maps to context row d in 1 mutex set.
(define test-dom
  (domain/kw #:state? list?
             #:n-actions 3
             #:transition (λ (state act) (cons act state))
             #:solved? (λ (state) (equal? state '(2 1 0 1)))))

(define (collect-contexts state _nd collect!)
  (collect! (min 4 (length state))))

(define eps 1e-6)
(define lnBtrain (log 100.0))
(define βw-depth0 0.5)

(define (make-test-cdb βw-depth)
  (define cdb (make-empty-CDB 3 #:lnBtrain lnBtrain #:βw-depth βw-depth))
  (extend-CDB! cdb (vector (vector (fxvector 0 1 2 3 4))))
  (define wmat (CDB-rerooter-matrix cdb))
  (matrix-set! wmat 0 0 0.0)
  (matrix-set! wmat 1 0 0.35)
  (matrix-set! wmat 2 0 -0.25)
  (matrix-set! wmat 3 0 0.60)
  (matrix-set! wmat 4 0 -0.10)
  (define πmat (CDB-policy-matrix cdb))
  (for ([r (in-range 5)])
    (matrix-set! πmat r 0 0.2)
    (matrix-set! πmat r 1 0.5)
    (matrix-set! πmat r 2 0.3))
  cdb)

;; Compute exact √LTS positive loss L_+ on a fixed trajectory act-seq
(define (compute-L+ cdb act-seq)
  (define predictor
    (CDB-predictor #:collect-contexts collect-contexts
                   #:cdb cdb
                   #:policy-ε-mix 0.0))
  (define res
    (root-lts test-dom '()
              #:max-visits 100
              #:pruning? #f
              #:wt-robust? #t
              #:result-collect #t
              #:get-p-acts+log-ut
              (wrap-get-p-acts+log-ut/replay #:act-seq act-seq
                                             #:get-p-acts+log-ut predictor)))
  (define vt-seq (dict-ref res 'vt-seq))
  (define p-act-seq (dict-ref res 'p-act-seq))
  (define τ (/ 1.0 (log 3.0)))
  (* (/ 1.0 τ)
     (log (for/sum ([vt (in-flvector vt-seq)]
                    [p  (in-flvector p-act-seq)])
            (expt (* vt p) (- τ))))))

;; Compute exact LTS trajectory loss (unnormalized by length): ∑_{d=0}^{d*-1} (-ln π_d)
(define (compute-L-LTS cdb act-seq)
  (define predictor
    (lts-rerooter-wrapper
     (CDB-predictor #:collect-contexts collect-contexts
                    #:cdb cdb
                    #:policy-ε-mix 0.0)))
  (define res
    (root-lts test-dom '()
              #:max-visits 100
              #:pruning? #f
              #:wt-robust? #t
              #:result-collect #t
              #:get-p-acts+log-ut
              (wrap-get-p-acts+log-ut/replay #:act-seq act-seq
                                             #:get-p-acts+log-ut predictor)))
  (for/sum ([p (in-flvector (dict-ref res 'p-act-seq))])
    (- (log p))))

;; Compute exact negative loss L_- = log-u<T over a fixed set of expanded nodes
(define (compute-L- cdb expanded-states+depths)
  (define predictor
    (CDB-predictor #:collect-contexts collect-contexts
                   #:cdb cdb
                   #:policy-ε-mix 0.0))
  (for/fold ([log-u<t -inf.0])
            ([st+d (in-list expanded-states+depths)]
             [step (in-naturals 1)])
    (define st (car st+d))
    (define d  (cdr st+d))
    (define nd (make-mock-node #:state st #:last-action #f #:depth d #:step step))
    (define-values (_p-acts log-ut) (predictor st nd))
    (if (= d 0)
        0.0
        (lg+ log-u<t log-ut))))

;; 1. Verify positive gradient (ctx-callback/positive-examples) vs finite differences
(let ()
  (define cdb (make-test-cdb βw-depth0))
  (define act-seq (fxvector 1 0 1 2))
  (define predictor0
    (CDB-predictor #:collect-contexts collect-contexts
                   #:cdb cdb
                   #:policy-ε-mix 0.0))
  (define res0
    (root-lts test-dom '()
              #:max-visits 100
              #:pruning? #f
              #:wt-robust? #t
              #:result-collect #t
              #:get-p-acts+log-ut
              (wrap-get-p-acts+log-ut/replay #:act-seq act-seq
                                             #:get-p-acts+log-ut predictor0)))
  (define w-grad (make-gradient-vector (CDB-rerooter-matrix cdb)))
  (define π-grad (make-gradient-vector (CDB-policy-matrix cdb)))
  (define bd-box (box 0.0))
  (define pos-cb
    (ctx-callback/positive-examples
     #:cdb cdb
     #:problem-idx 0
     #:rerooter-gradient w-grad
     #:policy-gradient π-grad
     #:βw-depth-grad-box bd-box
     #:act-seq act-seq
     #:grad-factor 1.0
     #:p-act-seq (dict-ref res0 'p-act-seq)
     #:vt-seq (dict-ref res0 'vt-seq)
     #:raw-vt-seq (dict-ref res0 'raw-vt-seq)))
  (void
   (root-lts-replay test-dom '()
                    #:act-seq act-seq
                    #:collect #f
                    #:get-p-acts+log-ut
                    (CDB-predictor #:collect-contexts collect-contexts
                                   #:cdb cdb
                                   #:policy-ε-mix 0.0
                                   #:ctx-callback pos-cb)))
  ;; Check each row r in 0..3 against finite difference of L_+
  (define wmat (CDB-rerooter-matrix cdb))
  (define wvec (matrix-vec wmat))
  (for ([r (in-range 4)])
    (define orig (shm-flvector-ref wvec r))
    (matrix-set! wmat r 0 (+ orig eps))
    (define L+hi (compute-L+ cdb act-seq))
    (matrix-set! wmat r 0 (- orig eps))
    (define L+lo (compute-L+ cdb act-seq))
    (matrix-set! wmat r 0 orig)
    (define fd-grad (/ (- L+hi L+lo) (* 2.0 eps)))
    (check-= (shm-flvector-ref w-grad r) fd-grad 1e-8
             (format "L+ row ~a grad" r)))

  ;; Check policy gradient against finite difference of L_+
  (define πmat (CDB-policy-matrix cdb))
  (define πvec (matrix-vec πmat))
  (for* ([r (in-range 4)]
         [a (in-range 3)])
    (define idx (+ (* r 3) a))
    (define orig (shm-flvector-ref πvec idx))
    (matrix-set! πmat r a (+ orig eps))
    (define L+hi (compute-L+ cdb act-seq))
    (matrix-set! πmat r a (- orig eps))
    (define L+lo (compute-L+ cdb act-seq))
    (matrix-set! πmat r a orig)
    (define fd-grad (/ (- L+hi L+lo) (* 2.0 eps)))
    (check-= (shm-flvector-ref π-grad idx) fd-grad 1e-8
             (format "L+ policy row ~a act ~a grad" r a)))

  ;; Check βw-depth positive gradient against finite difference of L_+
  (set-CDB-βw-depth! cdb (+ βw-depth0 eps))
  (define L+bd-hi (compute-L+ cdb act-seq))
  (set-CDB-βw-depth! cdb (- βw-depth0 eps))
  (define L+bd-lo (compute-L+ cdb act-seq))
  (set-CDB-βw-depth! cdb βw-depth0)
  (define fd-bd-grad (/ (- L+bd-hi L+bd-lo) (* 2.0 eps)))
  (check-= (unbox bd-box) fd-bd-grad 1e-8 "L+ βw-depth grad")

  (close-shm-flvector w-grad)
  (close-shm-flvector π-grad)
  (close-CDB cdb))

;; 2. Verify full Pass 1 + Pass 2 (L_+ + L_-) gradient in search+update-gradient! vs finite differences
(let ()
  (define cdb (make-test-cdb βw-depth0))
  ;; Pass 1: solve problem and record expanded states up to solution-iter
  (define pass1-res
    (search+update-gradient! test-dom '()
                             #:problem-idx 0
                             #:problem-weight #f
                             #:prev-act-seq #f
                             #:prev-solution-iter #f
                             #:prev-solution-log-u<T #f
                             #:rerooter-gradient #f
                             #:policy-gradient #f
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #f
                             #:wt-robust? #t
                             #:pruning? #f))
  (define act-seq (dict-ref pass1-res 'act-seq))
  (define sol-iter (dict-ref pass1-res 'solution-iter))
  (define sol-log-u<T (dict-ref pass1-res 'solution-log-u<T))

  ;; Record the exact sequence of expanded (state . depth) during Pass 2
  (define expanded-states+depths '())
  (define-ctx-callback (rec-cb #:ctxs _ctxs #:rows _rows #:n-selected-rows _n
                               #:domain-state st #:nd nd #:p-acts _p #:log-ut _lu)
    (set! expanded-states+depths (cons (cons st (node-depth nd)) expanded-states+depths)))
  (void
   (root-lts test-dom '()
             #:max-visits sol-iter
             #:visits-slack-factor #f
             #:pruning? #f
             #:wt-robust? #t
             #:result-collect #f
             #:get-p-acts+log-ut
             (CDB-predictor #:collect-contexts collect-contexts
                            #:cdb cdb
                            #:policy-ε-mix 0.0
                            #:ctx-callback rec-cb)))
  (set! expanded-states+depths (reverse expanded-states+depths))
  (check-= (compute-L- cdb expanded-states+depths)
           sol-log-u<T
           1e-12
           "Incremental solution-log-u<T matches exact log-sum-exp over expanded nodes")

  ;; Pass 2: accumulate analytical gradients
  (define w-grad (make-gradient-vector (CDB-rerooter-matrix cdb)))
  (define π-grad (make-gradient-vector (CDB-policy-matrix cdb)))
  (define pass2-res
    (search+update-gradient! test-dom '()
                             #:problem-idx 0
                             #:problem-weight 1.0
                             #:prev-act-seq act-seq
                             #:prev-solution-iter sol-iter
                             #:prev-solution-log-u<T sol-log-u<T
                             #:rerooter-gradient w-grad
                             #:policy-gradient π-grad
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #f
                             #:wt-robust? #t
                             #:pruning? #f))
  (define bd-grad (dict-ref pass2-res 'βw-depth-grad))

  (define (total-loss cdb-arg bd-arg)
    (define prev-bd (CDB-βw-depth cdb-arg))
    (set-CDB-βw-depth! cdb-arg bd-arg)
    (define res
      (+ (compute-L+ cdb-arg act-seq)
         (compute-L- cdb-arg expanded-states+depths)))
    (set-CDB-βw-depth! cdb-arg prev-bd)
    res)

  (define wmat (CDB-rerooter-matrix cdb))
  (define wvec (matrix-vec wmat))
  (for ([r (in-range 5)])
    (define orig (shm-flvector-ref wvec r))
    (matrix-set! wmat r 0 (+ orig eps))
    (define L-hi (total-loss cdb βw-depth0))
    (matrix-set! wmat r 0 (- orig eps))
    (define L-lo (total-loss cdb βw-depth0))
    (matrix-set! wmat r 0 orig)
    (define fd-grad (/ (- L-hi L-lo) (* 2.0 eps)))
    (check-= (shm-flvector-ref w-grad r) fd-grad 1e-8
             (format "Total L+ + L- row ~a grad" r)))

  (define L-bd-hi (total-loss cdb (+ βw-depth0 eps)))
  (define L-bd-lo (total-loss cdb (- βw-depth0 eps)))
  (define fd-bd-grad (/ (- L-bd-hi L-bd-lo) (* 2.0 eps)))
  (check-= bd-grad fd-bd-grad 1e-8 "Total L+ + L- βw-depth grad")

  (close-shm-flvector w-grad)
  (close-shm-flvector π-grad)
  (close-CDB cdb))

;; 3. Verify --lts (lts? = #t, ctx-callback/LTS) exact problem-weighted unnormalized cross-entropy
(let ()
  (define cdb (make-test-cdb βw-depth0))
  (define pb-weight 1.75)
  (define pass1-res
    (search+update-gradient! test-dom '()
                             #:problem-idx 0
                             #:problem-weight #f
                             #:prev-act-seq #f
                             #:prev-solution-iter #f
                             #:prev-solution-log-u<T #f
                             #:rerooter-gradient #f
                             #:policy-gradient #f
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #t
                             #:wt-robust? #t
                             #:pruning? #f))
  (check-true (result-solved? pass1-res))
  (define act-seq (dict-ref pass1-res 'act-seq))
  (define sol-iter (dict-ref pass1-res 'solution-iter))

  (define π-grad (make-gradient-vector (CDB-policy-matrix cdb)))
  (define pass2-res
    (search+update-gradient! test-dom '()
                             #:problem-idx 0
                             #:problem-weight pb-weight
                             #:prev-act-seq act-seq
                             #:prev-solution-iter sol-iter
                             #:prev-solution-log-u<T #f
                             #:rerooter-gradient #f
                             #:policy-gradient π-grad
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #t
                             #:wt-robust? #t
                             #:pruning? #f))
  (check-false (dict-ref pass2-res 'βw-depth-grad))

  (define πmat (CDB-policy-matrix cdb))
  (define πvec (matrix-vec πmat))
  (for* ([r (in-range 5)]
         [a (in-range 3)])
    (define idx (+ (* r 3) a))
    (define orig (shm-flvector-ref πvec idx))
    (matrix-set! πmat r a (+ orig eps))
    (define L-hi (* pb-weight (compute-L-LTS cdb act-seq)))
    (matrix-set! πmat r a (- orig eps))
    (define L-lo (* pb-weight (compute-L-LTS cdb act-seq)))
    (matrix-set! πmat r a orig)
    (define fd-grad (/ (- L-hi L-lo) (* 2.0 eps)))
    (check-= (shm-flvector-ref π-grad idx) fd-grad 1e-8
             (format "LTS policy row ~a act ~a grad" r a)))

  (close-shm-flvector π-grad)
  (close-CDB cdb))

;; 4. Verify soft-pruning? (#t) Pass 1 + Pass 2 (L_+ + L_-) gradients vs finite differences
;;    with partial-state aliasing (qt >= 2 both off-path and along the solution path)
(let ()
  (define partial-dom
    (domain/kw #:state? list?
               #:n-actions 3
               #:transition (λ (state act) (cons act state))
               #:solved? (λ (state) (equal? state '(2 1 0 1)))
               #:get-visited-key (λ (state) (modulo (apply + state) 2))))
  (define cdb (make-test-cdb βw-depth0))
  (define pass1-res
    (search+update-gradient! partial-dom '()
                             #:problem-idx 0
                             #:problem-weight #f
                             #:prev-act-seq #f
                             #:prev-solution-iter #f
                             #:prev-solution-log-u<T #f
                             #:rerooter-gradient #f
                             #:policy-gradient #f
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #f
                             #:wt-robust? #t
                             #:pruning? #f
                             #:soft-pruning? #t))
  (check-true (result-solved? pass1-res))
  (define act-seq (dict-ref pass1-res 'act-seq))
  (define sol-iter (dict-ref pass1-res 'solution-iter))
  (define sol-log-u<T (dict-ref pass1-res 'solution-log-u<T))

  ;; Record exact expanded (state depth qt) during Pass 2 and multiplicities along solution path
  (define expanded-nodes '())
  (define obs-counts (make-hash))
  (define get-key (domain-get-visited-key partial-dom))
  (define-ctx-callback (rec-cb #:ctxs _ctxs #:rows _rows #:n-selected-rows _n
                               #:domain-state st #:nd nd #:p-acts _p #:log-ut _lu)
    (define k (get-key st))
    (define q (+ 1 (hash-ref obs-counts k 0)))
    (hash-set! obs-counts k q)
    (set! expanded-nodes (cons (list st (node-depth nd) q) expanded-nodes)))
  (define rec-res
    (root-lts partial-dom '()
              #:max-visits sol-iter
              #:visits-slack-factor #f
              #:pruning? #f
              #:soft-pruning? #t
              #:wt-robust? #t
              #:result-collect '(vt-seq raw-vt-seq)
              #:get-p-acts+log-ut
              (CDB-predictor #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:ctx-callback rec-cb)))
  (set! expanded-nodes (reverse expanded-nodes))
  (define path-qt-seq
    (for/flvector #:length (fxvector-length act-seq)
      ([vt (in-flvector (dict-ref rec-res 'vt-seq))]
       [rv (in-flvector (dict-ref rec-res 'raw-vt-seq))])
      (/ rv vt)))
  (check-true (for/or ([q (in-flvector path-qt-seq)]) (> q 1.5)))

  (define (compute-soft-loss cdb-arg bd-arg)
    (define prev-bd (CDB-βw-depth cdb-arg))
    (set-CDB-βw-depth! cdb-arg bd-arg)
    (define pred
      (CDB-predictor #:collect-contexts collect-contexts
                     #:cdb cdb-arg
                     #:policy-ε-mix 0.0))
    (define rep
      (root-lts partial-dom '()
                #:max-visits 100
                #:pruning? #f
                #:soft-pruning? #f
                #:wt-robust? #t
                #:result-collect #t
                #:get-p-acts+log-ut
                (wrap-get-p-acts+log-ut/replay #:act-seq act-seq
                                               #:get-p-acts+log-ut pred)))
    (define raw-vts (dict-ref rep 'vt-seq))
    (define p-acts  (dict-ref rep 'p-act-seq))
    (define τ (/ 1.0 (log 3.0)))
    (define L+
      (* (/ 1.0 τ)
         (log (for/sum ([rv (in-flvector raw-vts)]
                        [qt (in-flvector path-qt-seq)]
                        [p  (in-flvector p-acts)])
                (expt (* (/ rv qt) p) (- τ))))))
    (define L-
      (for/fold ([log-u<t -inf.0])
                ([item (in-list expanded-nodes)]
                 [step (in-naturals 1)])
        (define st (first item))
        (define d  (second item))
        (define qt (third item))
        (define nd (make-mock-node #:state st #:last-action #f #:depth d #:step step))
        (define-values (_pa log-ut) (pred st nd))
        (if (= d 0)
            0.0
            (lg+ log-u<t (- log-ut (log (exact->inexact qt)))))))
    (set-CDB-βw-depth! cdb-arg prev-bd)
    (+ L+ L-))

  (define w-grad (make-gradient-vector (CDB-rerooter-matrix cdb)))
  (define π-grad (make-gradient-vector (CDB-policy-matrix cdb)))
  (define pass2-res
    (search+update-gradient! partial-dom '()
                             #:problem-idx 0
                             #:problem-weight 1.0
                             #:prev-act-seq act-seq
                             #:prev-solution-iter sol-iter
                             #:prev-solution-log-u<T sol-log-u<T
                             #:rerooter-gradient w-grad
                             #:policy-gradient π-grad
                             #:max-visits 200
                             #:visits-slack-factor 1.0
                             #:collect-contexts collect-contexts
                             #:cdb cdb
                             #:policy-ε-mix 0.0
                             #:learn-βw-depth? #t
                             #:lts? #f
                             #:wt-robust? #t
                             #:pruning? #f
                             #:soft-pruning? #t))
  (define bd-grad (dict-ref pass2-res 'βw-depth-grad))

  (define wmat (CDB-rerooter-matrix cdb))
  (define wvec (matrix-vec wmat))
  (for ([r (in-range 5)])
    (define orig (shm-flvector-ref wvec r))
    (matrix-set! wmat r 0 (+ orig eps))
    (define L-hi (compute-soft-loss cdb βw-depth0))
    (matrix-set! wmat r 0 (- orig eps))
    (define L-lo (compute-soft-loss cdb βw-depth0))
    (matrix-set! wmat r 0 orig)
    (define fd-grad (/ (- L-hi L-lo) (* 2.0 eps)))
    (check-= (shm-flvector-ref w-grad r) fd-grad 1e-8
             (format "Soft-pruning L+ + L- row ~a grad" r)))

  (define L-bd-hi (compute-soft-loss cdb (+ βw-depth0 eps)))
  (define L-bd-lo (compute-soft-loss cdb (- βw-depth0 eps)))
  (define fd-bd-grad (/ (- L-bd-hi L-bd-lo) (* 2.0 eps)))
  (check-= bd-grad fd-bd-grad 1e-8 "Soft-pruning L+ + L- βw-depth grad")

  (close-shm-flvector w-grad)
  (close-shm-flvector π-grad)
  (close-CDB cdb))
