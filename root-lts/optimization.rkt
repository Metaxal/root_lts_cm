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

(require (for-syntax syntax/parse racket/base)
         racket/match
         racket/vector
         racket/flonum
         racket/fixnum
         (only-in "from-lts-cm/misc.rkt" ids->assoc ++)
         assert2
         jobsched
         "cdb.rkt"
         "flonum.rkt"
         "search-and-learn.rkt"
         define2/struct2
         "assoc-logger.rkt"
         timev
         shm/shm-flvector
         define2)

(provide current-optim-name
         in-matrix-segments ; from "search-and-learn.rkt"
         flproject
         flvector-extend
         (struct-out optimizer)
         make-optimizer
         (struct-out optim-pair)
         optim-pair/kw ; from struct2
         optimize-step!
         optimize-pair-step!
         extend-optim-pair!
         define-optimizer-update!
         make-update-β)

(define current-optim-name (make-parameter #f)) ; used for logging only

(define (log-gradient-stats ∑abs-g ∑g n-params n-params-pos-abs-g max-abs-g)
  (when (and (> ∑abs-g 0.) (current-optim-name))
    (define sum-abs-g ∑abs-g)
    (define sum-g ∑g)
    (assoc-log! (string->symbol (format "optim-~a" (current-optim-name)))
                (ids->assoc sum-abs-g sum-g n-params n-params-pos-abs-g max-abs-g))))

;; Returns a copy of v with length new-length, with remaining values initialized to 0.
(define (flvector-extend v new-length)
  (assert (>= new-length (flvector-length v)))
  (define w (make-flvector new-length))
  (flvector-copy! w 0 v)
  w)


;; Projection of x within [low, high]
(define-syntax-rule (flproject low x high)
  (flmax low (flmin x high)))

(struct optimizer (extend-state update! [state #:mutable]) #:transparent)

(define (make-optimizer #:! extend-state #:! update! #:! state)
  (optimizer extend-state update! state))

(define (extend-optimizer! #:optimizer optzer #:! new-matrix)
  (match-define (optimizer extend-state _update! state) optzer)
  (set-optimizer-state! optzer (extend-state state new-matrix)))

;; One step of optimization on the server side. Mutates `mat` in place.
(define (optimize-step! #:! cdb
                        #:matrix mat
                        #:optimizer optzer
                        #:! gradient-names
                        #:! sched
                        #:! optim-iter)
  (define update! (optimizer-update! optzer))

  (assert (>= optim-iter 1))

  (unless (CDB-empty? cdb)
    (define n-params (matrix-n-params mat))

    ;;; Sum the gradients per block
    (define n-workers (scheduler-n-workers sched))
    (define n-segments (min n-workers (matrix-n-rows mat)))
    (define dsts (timev "make-dst-gradients" (make-dst-gradient mat n-segments))) ; closed below
    (timev "sum-gradients"
           (sum-gradients sched
                          #:src-names gradient-names
                          #:dst-names (vector-map shm-flvector-name dsts)
                          #:matrix mat))

    ;; Gradient stats for logging
    (define-values (n-params-pos-abs-g ∑abs-g ∑g max-abs-g)
      (timev "sum-|g|"
             (for/fold ([n+ 0]
                        [∑abs-g 0.]
                        [∑g 0.]
                        [max-abs-g 0.])
                       ([gradient-block (in-vector dsts)]
                        #:when #t
                        [g      (in-shm-flvector gradient-block)])
               (define gabs (flabs g))
               (if (zero? g)
                   (values n+ ∑abs-g ∑g max-abs-g)
                   (values (+ 1 n+) (fl+ ∑abs-g gabs) (fl+ ∑g g) (flmax max-abs-g gabs))))))

    (when (and ∑abs-g (> n-params 0))
      (log-gradient-stats ∑abs-g ∑g n-params n-params-pos-abs-g max-abs-g))

    (timev "update!"
           (update! #:cdb cdb
                    #:optimizer optzer
                    #:matrix mat
                    #:gradient-blocks dsts
                    #:optim-iter optim-iter))

    (for ([dst (in-vector dsts)]) (close-shm-flvector dst))))

;; βmatrix: shm-flvector
(define (make-update-β #:! βmatrix
                       #:! β-low
                       #:! β-high
                       #:! η)
  (assert (shm-flvector? βmatrix))
  (assert (fl<= β-low β-high))
  (assert (fl<= 0. η))
  (define n-updates 0)
  ;; sum-η×updates = ||β_{t+1} - βt||_1 before projection.
  ;; This value should be kept well bounded otherwise the model may become unstable.
  ;; Note that this value should *not* depend on the number of actions (or outputs) because
  ;; ∑a ||g_{t,c,a}||² ≤ 2.
  ;; Thus this values for the rerooter and for the policy should be on par.
  ;; The sum will increase as the number of parameters increases, but not the average.
  ;; With learning, both values should go down.
  (define sum-η×updates 0.)
  (define sum-signed-Δβ 0.)
  (define max-η×update 0.)

  (define (do-update! #:! idx #:! old-β #:! update)
    (assert (rational? update) idx η old-β update)
    (define η×update (fl* η update))
    (define abs-η×update (flabs η×update))
    (++ n-updates)
    (set! sum-η×updates (fl+ sum-η×updates abs-η×update))
    (set! max-η×update (flmax max-η×update abs-η×update))
    (define β-updated (fl- old-β η×update))
    (assert (rational? β-updated) idx η old-β update β-updated β-low β-high)
    (define β-projected (flproject β-low β-updated β-high))
    (set! sum-signed-Δβ (fl+ sum-signed-Δβ (fl- β-projected old-β)))
    (unsafe-shm-flvector-set! βmatrix idx β-projected))

  (define (finalize)
    (define avg-η×updates
      (if (zero? n-updates)
          0.
          (/ sum-η×updates n-updates)))
    (assoc-log-assoc!
     (map (λ (p) (cons (string->symbol (format "~a-~a" (car p) (current-optim-name)))
                       (cdr p)))
          (ids->assoc sum-η×updates sum-signed-Δβ avg-η×updates max-η×update n-updates))))

  (values do-update! finalize))

;====================================;
;=== For both rerooter and policy ===;
;====================================;

(struct2 optim-pair (rerooter policy) #:transparent)

(define (optimize-pair-step! #:! cdb
                             #:optim-pair optims
                             #:! rerooter-gradient-names
                             #:! policy-gradient-names
                             #:! sched
                             #:! optim-iter)
  (unless (pair? policy-gradient-names)
    (error 'optimize-pair-step!
           "Expected non-empty policy-gradient-names list, got: ~v"
           policy-gradient-names))
  (define rerooter-opt (optim-pair-rerooter optims))
  (when rerooter-opt
    (unless (pair? rerooter-gradient-names)
      (error 'optimize-pair-step!
             "Expected non-empty rerooter-gradient-names list when rerooter optimizer is active, got: ~v"
             rerooter-gradient-names))
    (parameterize ([current-optim-name "rerooter"])
      (timev
       "update rerooter"
       (optimize-step!
        #:cdb cdb
        #:matrix (CDB-rerooter-matrix cdb)
        #:gradient-names rerooter-gradient-names
        #:sched sched
        #:optim-iter optim-iter
        #:optimizer rerooter-opt))))
  (parameterize ([current-optim-name "policy"])
    (timev
     "update policy"
     (optimize-step!
      #:cdb cdb
      #:matrix (CDB-policy-matrix cdb)
      #:gradient-names policy-gradient-names
      #:sched sched
      #:optim-iter optim-iter
      #:optimizer (optim-pair-policy optims))))
  (void))

(define (extend-optim-pair! optims cdb)
  (when (optim-pair-rerooter optims)
    (timev "extend-rerooter!"
           (extend-optimizer! #:optimizer (optim-pair-rerooter optims)
                              #:new-matrix (CDB-rerooter-matrix cdb))))
  (timev "extend-policy!"
         (extend-optimizer! #:optimizer (optim-pair-policy optims)
                            #:new-matrix (CDB-policy-matrix cdb))))

;==============================;
;=== Helpers for optimizers ===;
;==============================;

(define-syntax (define-optimizer-update! stx)
  (syntax-parse stx
    #:literals ()
    [(_ (my-update! (~alt (~once (~seq #:optimizer optzer))
                          (~once (~seq #:cdb cdb))
                          (~once (~seq #:matrix mat))
                          (~once (~seq #:gradient-blocks gradient-blocks))
                          (~once (~seq #:optim-iter optim-iter)))
                    ...)
        body ...)
     #'(define (my-update! #:optimizer optzer
                           #:cdb cdb
                           #:matrix mat
                           #:gradient-blocks gradient-blocks
                           #:optim-iter optim-iter)
         body ...)]))
