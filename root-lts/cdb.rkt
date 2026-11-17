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
         racket/file
         racket/path
         racket/fixnum
         racket/math
         racket/match
         racket/vector
         racket/unsafe/ops
         ffi/unsafe
         "from-lts-cm/misc.rkt"
         racket/flonum
         shm/shm-flvector
         shm/shm-fxvector
         shm/shm-fxhash
         shm/fasl
         timev
         "assoc-logger.rkt"
         "collector.rkt"
         "root-lts.rkt"
         "softmax-ffi.rkt"
         define2)

(provide (all-defined-out))

#| Context DataBases (CDB)

A CDB holds:
* the parameter matrix of the rerooter of size R×Cw
* the parameter matrix of the policy   of size R×Cπ
* a vector of dictionaries from context number to a row in the matrices. One dictionary per mutex set.
  They are called mutex dicts.

The matrices have the same number of rows.

The CDB is held in shared memory, mostly to reduce the memory load (otherwise it would be copied
n-workers times), but it also avoids the cost of transferring updates between the server and the
workers.
Additionally, loading and saving from/to disk is significantly faster as we can use mmap and memcpy.

To hold the mutex dicts in shared memory, we implemented a new hashtable based on C vectors
(see shm/shm-fxhash). Fortunately, these hashtables can be faster than Racket hasheqs, but require
more memory.

During the search on a mini-batch, the CDBs are not modified by the workers.
After a mini-batch, an optimization pass is performed, where the server (acting as the learner)
modifies the CDBs, possibly replacing the C arrays with new C arrays, and sharing the new shared
objects with the workers for the next mini-batch.
|#

;; Synchronization matters:
;; No semaphores are needed with the current design, by making sure that if a process is writing
;; to a shared memory object, no other process is reading or writing to it.
;; There can be multiple concurrent readers.

;; βmatrix for either the rerooter or the policy
;; mat: shm-flvector
;; (shm-flvector-length mat) = n-rows × n-cols
;;   (although in the future it may be ≥ instead, to avoid extending the matrix too often?)
(struct matrix ([n-rows #:mutable] n-cols [vec #:mutable]) #:prefab)

(define (matrix-n-params mat)
  (* (matrix-n-rows mat) (matrix-n-cols mat)))

;; Slow, use it only for non-time-sensitive situations (like tests)
(define (matrix-set! mat row col v)
  (match-define (matrix n-rows n-cols vec) mat)
  (shm-flvector-set! vec (+ col (* row n-cols)) v))

;; Prefab so as to be serializable
;; mutex-dicts : (or #f (vector-of shm-fxhash))
;;   one hasheq per mutex set, translating a context integer to an index in the β matrix
;;   If #f, then n-rows = 0.
;; rerooter-matrix : matrix (n-rows × 1)
;; policy-matrix : matrix (n-rows × n-actions)
;; lnBtrain : flonum? constant rerooter bias ln(B_train)
;; βw-depth : flonum? learned rerooter depth parameter β^w_depth
(struct CDB ([mutex-dicts #:mutable] rerooter-matrix policy-matrix lnBtrain [βw-depth #:mutable]) #:prefab)

(define (make-empty-mutex-dict)
  (make-shm-fxhash #:more-bits 1))

(define (CDB-n-rows cdb)
  (matrix-n-rows (CDB-rerooter-matrix cdb)))

(define (CDB-rerooter-n-cols cdb)
  (matrix-n-cols (CDB-rerooter-matrix cdb)))

(define (CDB-policy-n-cols cdb)
  (matrix-n-cols (CDB-policy-matrix cdb)))

(define (CDB-rerooter-n-params cdb)
  (matrix-n-params (CDB-rerooter-matrix cdb)))

(define (CDB-policy-n-params cdb)
  (matrix-n-params (CDB-policy-matrix cdb)))

;; policy-n-cols = number of actions
(define (make-empty-CDB policy-n-cols #:! lnBtrain #:! βw-depth)
  (unless (exact-positive-integer? policy-n-cols)
    (raise-argument-error 'make-empty-CDB "exact-positive-integer?" policy-n-cols))
  (unless (and (real? lnBtrain) (rational? lnBtrain))
    (error 'make-empty-CDB "Expected finite real lnBtrain, got: ~v" lnBtrain))
  (unless (and (real? βw-depth) (rational? βw-depth))
    (error 'make-empty-CDB "Expected finite real βw-depth, got: ~v" βw-depth))
  (CDB #f
       (matrix 0 1 (make-shm-flvector 0))
       (matrix 0 policy-n-cols (make-shm-flvector 0))
       (real->double-flonum lnBtrain)
       (real->double-flonum βw-depth)))

(define (CDB-n-mutex-sets cdb)
  (and (not (CDB-empty? cdb))
       (vector-length (CDB-mutex-dicts cdb))))

(define (CDB-empty? cdb)
  (= (CDB-n-rows cdb) 0))

(define (save-CDB cdb file #:? exists)
  (make-directory* (path-only file))
  (fast-save cdb file #:exists exists))

(define (load-CDB file)
  (with-handlers ([exn:fail? (λ (e)
                               (eprintf "Cannot load CDB from file: ~a\n" file)
                               (raise e))])
    (define raw (fast-load file))
    (define res
      (cond
        [(CDB? raw) raw]
        ;; Backward compatibility with 4-field CDBs saved without lnBtrain:
        [(and (struct? raw)
              (let ([k (prefab-struct-key raw)])
                (and (pair? k) (eq? (car k) 'CDB)))
              (= (vector-length (struct->vector raw)) 5))
         (match-define (vector _ m r p bd) (struct->vector raw))
         (CDB m r p 9.9 bd)]
        [else
         (error 'load-CDB
                "File ~a does not contain a recognized CDB struct (got: ~v)"
                file
                (or (prefab-struct-key raw) raw))]))
    (unless (and (flonum? (CDB-lnBtrain res)) (rational? (CDB-lnBtrain res)))
      (error 'load-CDB "Invalid non-finite lnBtrain in ~a: ~v" file (CDB-lnBtrain res)))
    (unless (and (flonum? (CDB-βw-depth res)) (rational? (CDB-βw-depth res)))
      (error 'load-CDB "Invalid non-finite βw-depth in ~a: ~v" file (CDB-βw-depth res)))
    res))

;; Use this function to make sure that the shared CDB is closed properly, and doesn't leak
;; shared memory (which can be persistent!)
(define (with-open-cdb cdb-file proc #:? [timev? (*timev?*)])
  (define cdb #f)
  (dynamic-wind
   (λ () (set! cdb (timev "load-CDB" #:disp? timev? (load-CDB cdb-file))))
   (λ () (proc cdb))
   (λ () (close-CDB cdb) (set! cdb #f))))

;===============;
;=== Helpers ===;
;===============;

;; Reference Racket implementation of ctxs->rows! (used in tests to verify equivalence with C).
;; `ctxs` is an flvector of exact-integer context IDs stored as IEEE-754 doubles.
(define (racket-ctxs->rows! cdb ctxs rows)
  (define n-rows 0)
  (define ctxs-len (flvector-length ctxs))
  (unless (CDB-empty? cdb)
    (define mutex-dicts     (CDB-mutex-dicts cdb))
    (define mutex-dicts-len (vector-length mutex-dicts))
    (unless (= ctxs-len mutex-dicts-len)
      (error 'ctxs->rows!
             (string-append
              "Context shape mismatch: the CDB has ~a mutex sets, but the current context collector produced ~a.\n"
              "Possible cause: the current collect-contexts function does not match the one used to create the CDB.")
             mutex-dicts-len
             ctxs-len))
    (when (< (flvector-length rows) mutex-dicts-len)
      (error 'ctxs->rows!
             "rows flvector length (~a) is smaller than CDB mutex-sets count (~a)"
             (flvector-length rows)
             mutex-dicts-len))
    (for ([i (in-range ctxs-len)]
          [mutex-dict (in-vector mutex-dicts)])
      (define ctx (fl->fx (unsafe-flvector-ref ctxs i)))
      (define row (shm-fxhash-ref mutex-dict ctx))
      (when row
        (unsafe-flvector-set! rows n-rows (fx->fl row))
        (++ n-rows))))
  n-rows)

;; Cache of packed C fxhash_c_t descriptor arrays (stored in an flvector of 5×8-byte slots per mutex dict)
;; keyed by CDB instance and invalidated when CDB-n-rows changes or in extend-CDB! / close-CDB.
(define cdb-c-tables-cache (make-weak-hasheq))

(define (get-cdb-c-tables cdb)
  (define n-rows (CDB-n-rows cdb))
  (define cached (hash-ref cdb-c-tables-cache cdb #f))
  (cond
    [(and cached (= (car cached) n-rows))
      (cdr cached)]
    [else
     (define mutex-dicts (CDB-mutex-dicts cdb))
     (define n-mds (vector-length mutex-dicts))
     (define tables-flv (make-flvector (* n-mds 5) 0.))
     (define tables-ptr (flvector->cpointer tables-flv))
     (for ([md (in-vector mutex-dicts)]
           [i (in-naturals)])
       (match-define (shm-fxhash-faslable seed n-bits KVs _count) (shm-fxhash->faslable md))
       (define kv-ptr (shm-fxvector-ptr KVs))
       (unless kv-ptr
         (error 'get-cdb-c-tables "CDB mutex-dict ~a has been closed (NULL pointer)" i))
       (define w (integer-length seed))
       (define w-m (max 0 (- w n-bits)))
       (define code-mask (- (fxlshift 1 n-bits) 1))
       (define kv-mask (- (fxlshift 1 (+ n-bits 1)) 1))
       (define base (* i 5))
       (ptr-set! tables-ptr _int64 base seed)
       (ptr-set! tables-ptr _int64 (+ base 1) w-m)
       (ptr-set! tables-ptr _int64 (+ base 2) code-mask)
       (ptr-set! tables-ptr _int64 (+ base 3) kv-mask)
       (ptr-set! tables-ptr _pointer (+ base 4) kv-ptr))
     (hash-set! cdb-c-tables-cache cdb (cons n-rows tables-flv))
     tables-flv]))

;; Fills in the rows flvector, which has the same length as ctxs, from left to right,
;; and returns the number of elements added.
;; We use an flvector to communicate both ctxs and rows with the C code without marshalling
;; (IEEE 754 double represents integers up to 2^53 with exact precision).
(define (ctxs->rows! cdb ctxs rows)
  (define ctxs-len (flvector-length ctxs))
  (cond
    [(CDB-empty? cdb) 0]
    [else
     (define mutex-dicts     (CDB-mutex-dicts cdb))
     (define mutex-dicts-len (vector-length mutex-dicts))
     (unless (= ctxs-len mutex-dicts-len)
       (error 'ctxs->rows!
              (string-append
               "Context shape mismatch: the CDB has ~a mutex sets, but the current context collector produced ~a.\n"
               "Possible cause: the current collect-contexts function does not match the one used to create the CDB.")
              mutex-dicts-len
              ctxs-len))
     (when (< (flvector-length rows) mutex-dicts-len)
       (error 'ctxs->rows!
              "rows flvector length (~a) is smaller than CDB mutex-sets count (~a)"
              (flvector-length rows)
              mutex-dicts-len))
     (define tables-flv (get-cdb-c-tables cdb))
     (define n-sel
       (ctxs_to_rows mutex-dicts-len
                     (flvector->cpointer tables-flv)
                     (flvector->cpointer ctxs)
                     (flvector->cpointer rows)))
     (when (< n-sel 0)
       (error 'ctxs->rows! "ctxs_to_rows failed with code ~a (n-mutex-sets: ~a)" n-sel mutex-dicts-len))
     n-sel]))

(struct ctx-callback-wrapper (proc need-ctxs?)
  #:property prop:procedure (struct-field-index proc))

;; A helper to make sure that all arguments are there. It's really just a normal define otherwise.
;; If the identifier bound to `#:ctxs` starts with `_` (e.g. `#:ctxs _ctxs`), `CDB-predictor`
;; skips copying `ctxs-flv` into a temporary `fxvector` on every node.
;; NOTICE: both `ctxs` and `rows` buffers are reused across node evaluations for efficiency,
;; so make a copy if you need to retain them beyond the callback call.
(define-syntax (define-ctx-callback stx)
  (syntax-parse stx
    #:literals ()
    [(_ (my-ctx-callback (~alt (~once (~seq #:ctxs ctxs:id))
                               (~once (~seq #:rows rows))
                               (~once (~seq #:n-selected-rows n-selected-rows))
                               (~once (~seq #:domain-state domain-state))
                               (~once (~seq #:nd nd))
                               (~once (~seq #:p-acts p-acts-id))
                               (~once (~seq #:log-ut log-ut-id)))
                         ...)
        body ...)
     #:with need-ctxs? (datum->syntax stx (not (regexp-match? #rx"^_" (symbol->string (syntax-e #'ctxs)))))
     #'(define my-ctx-callback
         (ctx-callback-wrapper
          (λ (#:ctxs ctxs
              #:rows rows
              #:n-selected-rows n-selected-rows
              #:domain-state domain-state
              #:nd nd
              #:p-acts p-acts-id
              #:log-ut log-ut-id)
            body ...)
          need-ctxs?))]))

;======================;
;=== Matrix Softmax ===;
;======================;

;; Racket wrapper function to the ffi function
(define (matrix-softmax mat
                        selected-rows ; flvector of length n_mutex_sets (or #f when n-selected-rows = 0)
                        #:? [n-selected-rows (if selected-rows (flvector-length selected-rows) 0)]
                        #:? [ε-mix 0.]
                        #:? [vec-out (make-flvector (matrix-n-cols mat))])
  (match-define (matrix n-rows n-cols βmatrix) mat)
  (define βptr (shm-flvector-ptr βmatrix))
  (when (and (> n-rows 0) (not βptr))
    (error 'matrix-softmax "Matrix shm-flvector has been closed (NULL pointer)"))

  (define result
    (softmax βptr
             n-rows
             n-cols
             (and selected-rows (flvector->cpointer selected-rows))
             n-selected-rows ; may be less than length of selected-rows
             ε-mix
             (flvector->cpointer vec-out)))
  (unless (= 0 result)
    (error 'matrix-softmax
           "C softmax returned error code ~a (n-rows: ~a, n-cols: ~a, n-selected-rows: ~a)"
           result n-rows n-cols n-selected-rows))
  vec-out)

;========================================;
;=== Predictor (get-p-acts+log-ut) ===;
;========================================;

(define (lts-rerooter-wrapper get-p-acts+log-ut)
  (λ (state nd)
    (define-values (p-acts _log-ut) (get-p-acts+log-ut state nd))
    (define log-ut (if (node-root? nd) 0.0 -inf.0))
    (values p-acts log-ut)))

;; Returns a predictor, which takes a domain state and a search node and returns
;; the actions probabilities (`p-acts`) and the unclipped rerooter log-potential (`log-ut`).
;; collect-contexts: domain-state search-node collector -> void
;; ctx-callback: see and use `define-ctx-callback`.
(define (CDB-predictor #:! collect-contexts
                       #:! cdb
                       #:! policy-ε-mix
                       #:? [ctx-callback #f]) ; see and use `define-ctx-callback`
  (match-define (CDB _mutex-dicts
                     rerooter-mat
                     policy-mat
                     lnBtrain
                     βw-depth)
    cdb)
  (define fl-lnBtrain (real->double-flonum lnBtrain))
  (define fl-βw-depth (real->double-flonum βw-depth))
  (define ε-mix (real->double-flonum policy-ε-mix))

  (define n-cols (matrix-n-cols policy-mat))
  (define n-cols-fl (fx->fl n-cols))
  (define uniform-p0
    (if (fl> ε-mix 0.0)
        (fl+ (fl/ ε-mix n-cols-fl)
             (fl/ (fl- 1.0 ε-mix) n-cols-fl))
        (fl/ 1.0 n-cols-fl)))
  (define uniform-flvec (make-flvector n-cols uniform-p0))
  (define p-acts-out    (make-flvector n-cols 0.0))
  (define sum-β-out     (make-flvector 1 0.0))

  (define need-ctxs?
    (and ctx-callback
         (if (ctx-callback-wrapper? ctx-callback)
             (ctx-callback-wrapper-need-ctxs? ctx-callback)
             #true)))

  (define rows #f)
  (define ctxs-flv #f)
  (define ctxs-len 0)
  (define ctx-idx 0)
  (define max-exact-fl-fixnum 9007199254740991)
  (define (fast-collect! v)
    (unless (and (fixnum? v) (fx<= 0 v max-exact-fl-fixnum) (fx< ctx-idx ctxs-len))
      (error 'CDB-predictor
             "Invalid context ~v at index ~a (expected fixnum in [0, 2^53 - 1] and index < ~a)"
             v ctx-idx ctxs-len))
    (unsafe-flvector-set! ctxs-flv ctx-idx (fx->fl v))
    (set! ctx-idx (fx+ ctx-idx 1)))
  (define ctxs #f)

  (define (get-contexts! domain-state nd)
    (cond [ctxs-flv
           (set! ctx-idx 0)
           (collect-contexts domain-state nd fast-collect!)
           (unless (fx= ctx-idx ctxs-len)
             (error 'CDB-predictor
                    "collect-contexts emitted ~a contexts, expected ~a"
                    ctx-idx ctxs-len))]
          [else
           ;; First time we request contexts. We don't yet know the number of mutex sets
           (define setter (make-fx->flvector-collector))
           (collect-contexts domain-state nd setter)
           (set! ctxs-flv (setter))
           (set! ctxs-len (flvector-length ctxs-flv))])
    ctxs-flv)

  ;; The predictor
  (λ (domain-state nd)
    (get-contexts! domain-state nd)
    (define n-mutex-sets ctxs-len)
    (unless rows
      (set! rows (make-flvector n-mutex-sets 0.)))
    (define d (node-depth nd))
    (define-values (n-selected-rows p-acts sum-βt)
      (cond
        [(CDB-empty? cdb)
         (values 0 uniform-flvec 0.0)]
        [else
         (define mutex-dicts (CDB-mutex-dicts cdb))
         (define mutex-dicts-len (vector-length mutex-dicts))
         (unless (= n-mutex-sets mutex-dicts-len)
           (error 'CDB-predictor
                  (string-append
                   "Context shape mismatch: the CDB has ~a mutex sets, but the current context collector produced ~a.\n"
                   "Possible cause: the current collect-contexts function does not match the one used to create the CDB.")
                  mutex-dicts-len
                  n-mutex-sets))
         (define cur-n-rows (matrix-n-rows policy-mat))
         (define tables-flv (get-cdb-c-tables cdb))
         (define policy-ptr (shm-flvector-ptr (matrix-vec policy-mat)))
         (define rerooter-ptr (shm-flvector-ptr (matrix-vec rerooter-mat)))
         (unless (and policy-ptr rerooter-ptr)
           (error 'CDB-predictor "CDB parameter matrix has been closed (NULL pointer)"))
         (define n-sel
           (cdb_predict_step n-mutex-sets
                             (flvector->cpointer tables-flv)
                             (flvector->cpointer ctxs-flv)
                             (flvector->cpointer rows)
                             policy-ptr
                             rerooter-ptr
                             cur-n-rows
                             n-cols
                             ε-mix
                             (if (fx= 0 d) 0 1)
                             (flvector->cpointer p-acts-out)
                             (flvector->cpointer sum-β-out)))
         (when (< n-sel 0)
           (error 'CDB-predictor
                  "cdb_predict_step failed with code ~a (n-rows: ~a, n-cols: ~a, n-mutex-sets: ~a)"
                  n-sel cur-n-rows n-cols n-mutex-sets))
         (values n-sel
                 (if (> n-sel 0) p-acts-out uniform-flvec)
                 (unsafe-flvector-ref sum-β-out 0))]))

    ;; log-u1 = 0.0 at root (d = 0); log-ut = sum-βt - lnBtrain - βw-depth * ln(d(n_t)) for d >= 1
    (define log-ut
      (if (fx= 0 d)
          0.0
          (fl- sum-βt fl-lnBtrain (fl* fl-βw-depth (fllog (fx->fl d))))))
    (assert (not (nan? log-ut)) rows n-selected-rows cdb)
    (when ctx-callback
      (when need-ctxs?
        (unless ctxs
          (set! ctxs (make-fxvector n-mutex-sets 0)))
        (for ([i (in-range n-mutex-sets)])
          (fxvector-set! ctxs i (fl->fx (unsafe-flvector-ref ctxs-flv i)))))
      (ctx-callback #:ctxs ctxs
                    #:rows rows
                    #:n-selected-rows n-selected-rows
                    #:domain-state domain-state
                    #:nd nd
                    #:p-acts p-acts
                    #:log-ut log-ut))
    (values p-acts log-ut)))

;=====================;
;=== Shared memory ===;
;=====================;

(struct matrix-share (n-rows n-cols vec-name) #:prefab)

(define (matrix->share mat)
  (match-define (matrix n-rows n-cols vec) mat)
  (matrix-share n-rows n-cols (shm-flvector-name vec)))

(define (share->matrix share)
  (match-define (matrix-share n-rows n-cols vec-name) share)
  (matrix n-rows n-cols (get-shm-flvector vec-name)))

(struct CDB-share (mutex-dict-names w-share π-share lnBtrain βw-depth) #:prefab)

;; Returns a sharable-CDB that can be sent to the workers via racket/fasl.
(define (CDB->share cdb)
  (match-define (CDB mutex-dicts rerooter policy lnBtrain βw-depth) cdb)
  (CDB-share (and mutex-dicts (vector-map shm-fxhash->share mutex-dicts))
             (matrix->share rerooter)
             (matrix->share policy)
             lnBtrain
             βw-depth))

(define (share->CDB share)
  (match-define (CDB-share mutex-dict-names rerooter policy lnBtrain βw-depth) share)
  (CDB (and mutex-dict-names (vector-map share->shm-fxhash mutex-dict-names))
       (share->matrix rerooter)
       (share->matrix policy)
       lnBtrain
       βw-depth))

(define (close-matrix mat)
  (close-shm-flvector (matrix-vec mat)))

;; Remember to close the CDB to close the shared memory blocks, especially if loaded
;; in DrRacket (whose process may terminate much later).
(define (close-CDB cdb)
  (hash-remove! cdb-c-tables-cache cdb)
  (match-define (CDB mutex-dicts rerooter policy _lnBtrain _βw-depth) cdb)
  (when mutex-dicts (for ([md (in-vector mutex-dicts)]) (close-shm-fxhash md)))
  (close-matrix rerooter)
  (close-matrix policy))

;==================;
;=== Extend CDB ===;
;==================;

;; Extends (at the end) the matrix with new rows.
(define (extend-matrix! mat n-new-rows)
  (assert (> n-new-rows 0))
  (match-define (matrix n-rows n-cols old-vec) mat)

  (define new-vec (make-shm-flvector (* n-cols (+ n-rows n-new-rows))))
  (shm-flvector-copy! new-vec 0 old-vec)
  (set-matrix-vec! mat new-vec)
  (set-matrix-n-rows! mat (+ n-rows n-new-rows))

  ;; close the old vector
  (close-shm-flvector old-vec))

;; Extends (mutates) the cdb with all the new contexts received from the workers.
;; new-ctxs-vec: (vectorof (vectorof fxvector?))
;;   vector of n-solutions-found elements. Each element is vector of n-mutex-sets fxvectors.
;;   The fxvectors contain the new contexts.
(define (extend-CDB! cdb new-ctxs-vec) ; -> void?
  (hash-remove! cdb-c-tables-cache cdb)
  (match-define (CDB mutex-dicts rerooter policy _lnBtrain _βw-depth) cdb)

  ;; Find the first non-empty mutex-dicts. They necessarily contain one fxvector per mutex set.
  (define workers-n-mutex-sets
    (for/or ([asolution-new-ctxs (in-vector new-ctxs-vec)])
      (define n (vector-length asolution-new-ctxs))
      (and (> n 0) n)))

  (when workers-n-mutex-sets
    ;; If mutex-dicts is #f, and we have new contexts we must create the mutex dicts
    (if mutex-dicts
        (unless (= workers-n-mutex-sets (vector-length mutex-dicts))
          (error 'extend-CDB!
                 (string-append
                  "Context shape mismatch: the CDB has ~a mutex sets, but worker solutions contain ~a.\n"
                  "Possible cause: the current collect-contexts function does not match the one used to create the CDB.")
                 (vector-length mutex-dicts)
                 workers-n-mutex-sets))
        (begin
          (set! mutex-dicts (build-vector workers-n-mutex-sets (λ _ (make-empty-mutex-dict))))
          (set-CDB-mutex-dicts! cdb mutex-dicts)))

    ;; Extend the mutex-dicts with the new contexts, and count the number of
    ;; distinct new contexts. Assign a new row to each new context.
    (define n-rows (CDB-n-rows cdb))
    (define n-new-rows 0)
    (for ([md (in-vector mutex-dicts)] ; top level to maximize cache hits
          [imd (in-naturals)]
          #:when #t
          [asolution-new-ctxs (in-vector new-ctxs-vec)])
      (define asolution-n-mutex-sets (vector-length asolution-new-ctxs))
      (unless (= 0 asolution-n-mutex-sets)
        ;; All workers' new mutex sets must have the same number (or none)
        (assert (= asolution-n-mutex-sets workers-n-mutex-sets))
        (define wmd (vector-ref asolution-new-ctxs imd))
        ;; The workers send fxvectors containing the new ctxs
        (for ([ctx (in-fxvector wmd)])
          (unless (shm-fxhash-ref md ctx) ; returns #f if not found
            (shm-fxhash-set! md ctx (+ n-rows n-new-rows))
            (++ n-new-rows)))))

    (assoc-log! 'n-mutex-sets workers-n-mutex-sets)
    (assoc-log! 'n-new-rows n-new-rows)

    ;; Necessarily n-new-rows > 0 here.
    ;; Now we extend the rerooter and policy matrices
    (extend-matrix! rerooter n-new-rows)
    (extend-matrix! policy   n-new-rows)))
