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

(require assert2
         racket/fixnum
         racket/dict
         racket/match
         racket/unsafe/ops
         ffi/unsafe
         "shm-fxvector.rkt"
         define2)

;; The KVs table may be replaced on rehash, so it is not exported directly.
(provide make-shm-fxhash
         share->shm-fxhash
         (struct-out shm-fxhash-share)
         shm-fxhash->share
         close-shm-fxhash
         shm-fxhash?
         shm-fxhash-count
         shm-fxhash-remove!
         shm-fxhash-set!
         shm-fxhash-ref
         shm-fxhash-keys
         shm-fxhash-values
         shm-fxhash->list
         make-hashint
         hashint-random-seed
         shm-fxhash-average-steps
         (struct-out shm-fxhash-faslable)
         shm-fxhash->faslable
         faslable->shm-fxhash
         with-fast-code)

;;; A hash table implementing linear probing in shared memory space:
;;; https://en.wikipedia.org/wiki/Linear_probing
;;; with multiplicative hashing:
;;; https://en.wikipedia.org/wiki/Universal_hashing#Avoiding_modular_arithmetic

(define sfxv-ref  shm-fxvector-ref)
(define sfxv-set! shm-fxvector-set!)
(define unsafe-sfxv-ref  unsafe-shm-fxvector-ref)
(define unsafe-sfxv-set! unsafe-shm-fxvector-set!)


;; Returns a 60bits random number.
(define (hashint-random-seed)
  ;; Sample for 60 bits:
  (+ (random (expt 2 30))
     (fxlshift (random (expt 2 30)) 30)))

;; The key is assumed to have at most 60 bits.
;; Following standard multiplicative hashing, we select the top `n-bits` of `seed * k`.
;; This is the fast, inlined version.
(define-syntax-rule (with-fast-code get-hash-code (seed n-bits) body ...)
  ;; let bindings don't apply to `body ...`
  (let ([+ unsafe-fx+]
        [- unsafe-fx-]
        [* unsafe-fx*]
        [fxand unsafe-fxand]
        [fxrshift unsafe-fxrshift]
        [fxlshift unsafe-fxlshift])
    (define w (integer-length seed))
    ;; With small probability, it could happen that the seed is too short
    ;; compared to the key, leading to too few selected bits.
    (define w-m (max 0 (- w n-bits)))
    (define code-mask (- (expt 2 n-bits) 1))
    (define-syntax-rule (get-hash-code k)
      (fxand (fxrshift (* seed k) w-m) code-mask))
    body ...))

;; Procedural version
(define (make-hashint #:! n-bits #:? [seed (hashint-random-seed)])
  (assert (<= 0 n-bits 60)) ; 60 max because of Racket's representation of fixnums
  (with-fast-code get-code (seed n-bits)
    (λ (k) (get-code k))))

(define max-key (most-positive-fixnum))

;; ref*: fast fxhash-ref procedure
(struct shm-fxhash (seed n-bits KVs count ref*)
  #:mutable ; all fields are mutable due to having to extend the table
  #:methods gen:dict
  [(define (dict-count fxh) (shm-fxhash-count fxh))
   (define (dict-ref fxh key [fail (λ () (raise-mismatch-error 'shm-fxhash-dict-ref "no value found for key: " key))])
     (assert (fixnum? key))
     (or (shm-fxhash-ref fxh key)
         (if (procedure? fail) (fail) fail)))
   (define (dict-set! fxh key val)
     (assert (fixnum? key))
     (assert (fixnum? val))
     (shm-fxhash-set! fxh key val))
   (define (dict-remove fxh key)
     (assert (fixnum? key))
     (void (shm-fxhash-remove! fxh key)))
   (define (dict-iterate-first fxh)
     (dict-iterate-next fxh -2))
   (define (dict-iterate-next fxh pos)
     (define KVs (shm-fxhash-KVs fxh))
     (define end (shm-fxvector-length KVs))
     ;; -3 because of dict-iterate-first
     (assert (< -3 pos end))
     (assert (even? pos))
     (let loop ([pos (+ pos 2)])
       (cond
         [(= pos end) #false]
         [(= -1 (sfxv-ref KVs pos))
          (loop (+ pos 2))]
         [else pos])))
   (define (dict-iterate-key fxh pos)
     (define KVs (shm-fxhash-KVs fxh))
     (define end (shm-fxvector-length KVs))
     (assert (< -1 pos end))
     (assert (even? pos))
     (define k (sfxv-ref KVs pos))
     (assert (>= k 0))
     k)
   (define (dict-iterate-value fxh pos)
     (define KVs (shm-fxhash-KVs fxh))
     (define end (shm-fxvector-length KVs))
     (assert (< -1 pos end))
     (define k (sfxv-ref KVs pos))
     (assert (>= k 0))
     (sfxv-ref KVs (+ pos 1)))
   (define (dict-keys fxh)
     (shm-fxhash-keys fxh))
   (define (dict-values fxh)
     (shm-fxhash-values fxh))
   (define (dict->list fxh)
     (shm-fxhash->list fxh))])

(define (fxhash-hasher fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (make-hashint #:n-bits n-bits #:seed seed))

;; Slow but fine if not used extensively
(define (fxhash-code fxh k)
  ((fxhash-hasher fxh) k))

;; Forces `idx` to be within the boundaries of the KVs table
;; KV is 2^(n-bits + 1) long.
;; We mask out the next to implement modulo 2^{n-bits + 1}
(define-syntax-rule (with-KVs-wrap-around KVs-wrap (n-bits) body ...)
  (let ()
    (define KV-mask (- (expt 2 (+ n-bits 1)) 1))
    (define-syntax-rule (KVs-wrap idx)
      (unsafe-fxand idx KV-mask))
    body ...))

;; KV-dic: dictionary of unique nonnegative fixnum keys to fixnum values.
;; more-bits: additional log2 capacity factor above (integer-length (dict-count KV-dic))
;;   (0 <= more-bits <= 30; default 1 keeps initial load factor <= 1/2).
(define (make-shm-fxhash [KV-dic '()] #:seed [seed (hashint-random-seed)] #:? [more-bits 1])
  (assert (<= 0 more-bits 30))
  (define n-keys (dict-count KV-dic))
  (define n-bits (+ more-bits (integer-length n-keys)))

  (define KVs (make-shm-fxvector (expt 2 (+ 1 n-bits)) -1)) ; +1 because of KV pairs
  (define fxh (shm-fxhash seed n-bits KVs 0 #f))
  (set-shm-fxhash-ref*! fxh (make-fxhash-ref fxh))

  ;; Specialized bulk insertion checking nonnegative fixnum keys, fixnum values, and uniqueness:
  (with-handlers ([(λ (_) #t)
                   (λ (e)
                     (close-shm-fxvector KVs)
                     (raise e))])
    (with-KVs-wrap-around KVs-wrap (n-bits)
      (with-fast-code get-code (seed n-bits)
        (let ([fx= unsafe-fx=]
              [fx+ unsafe-fx+]
              [* unsafe-fx*]
              [sfxv-ref unsafe-sfxv-ref]
              [fxand unsafe-fxand]
              [fxrshift unsafe-fxrshift]
              [fxlshift unsafe-fxlshift])
          (for ([(k v) (in-dict KV-dic)])
            (unless (and (fixnum? k) (<= 0 k max-key))
              (raise-argument-error 'make-shm-fxhash "nonnegative fixnum?" k))
            (unless (fixnum? v)
              (raise-argument-error 'make-shm-fxhash "fixnum?" v))
            (define code (get-code k))
            (let loop ([idx (fxlshift code 1)])
              (define k2 (sfxv-ref KVs idx))
              (cond [(fx= k2 -1)
                     (sfxv-set! KVs idx k)
                     (sfxv-set! KVs (fx+ idx 1) v)]
                    [(fx= k2 k)
                     (error 'make-shm-fxhash "duplicate key in initial dictionary: ~a" k)]
                    [else
                     (loop (KVs-wrap (fx+ idx 2)))]))))))
    (set-shm-fxhash-count! fxh n-keys))

  fxh)

;; Rebuilds KVs with a new seed and doubled capacity when load exceeds 1/2.
(define (fxhash-rehash! fxh)
  (match (make-shm-fxhash fxh)
    [(shm-fxhash seed n-bits KVs n-keys ref*)
     (close-shm-fxhash fxh)
     (set-shm-fxhash-seed!   fxh seed)
     (set-shm-fxhash-n-bits! fxh n-bits)
     (set-shm-fxhash-KVs!    fxh KVs)
     (set-shm-fxhash-count!  fxh n-keys)
     (set-shm-fxhash-ref*!   fxh ref*)]))

;; If average load > 1/2, double the size, reinsert everything, and create a new seed.
(define (shm-fxhash-set! fxh k v)
  (assert (and (fixnum? k) (<= 0 k max-key)) k max-key v)
  (assert (fixnum? v) k v)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (cond
    [(>= n-keys (expt 2 (- n-bits 1))) ; >= is important o.w. n-bits will not change
     (fxhash-rehash! fxh)
     (shm-fxhash-set! fxh k v)]
  [else
   (define code (fxhash-code fxh k))
    (with-KVs-wrap-around KVs-wrap (n-bits)
      (let loop ([idx (fxlshift code 1)])
        (define k2 (sfxv-ref KVs idx))
        (cond [(or (= k2 k) (= k2 -1))
               (sfxv-set! KVs idx k)
               (sfxv-set! KVs (+ idx 1) v)
               (when (= k2 -1)
                 (set-shm-fxhash-count! fxh (+ n-keys 1)))]
              [else
               (loop (KVs-wrap (+ idx 2)))])))]))

;; Returns whether the key was present. The table capacity is not shrunk on removal.
(define (shm-fxhash-remove! fxh k)
  (unless (and (fixnum? k) (<= 0 k max-key))
    (raise-argument-error 'shm-fxhash-remove! "nonnegative fixnum?" k))
  ;; First find the key, then find the last key in the probing sequence, and move the last key
  ;; to the empty slot (unless this was the last key)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (define code (fxhash-code fxh k))

  (with-KVs-wrap-around KVs-wrap (n-bits)
    (let loop ([idx (* 2 code)])
      (define k2 (sfxv-ref KVs idx))
      (cond [(= -1 k2)
             ; key not found
             #false]
            [(= k2 k)
             ;; Key k found.
             ;; If k isn't the last key in the probing sequence, move the last key in the probing
             ;; sequence into k's slot.
             (define idx2 (KVs-wrap (+ idx 2)))
             (cond
               [(= -1 (sfxv-ref KVs idx2))
                (sfxv-set! KVs idx -1)
                (sfxv-set! KVs (+ idx 1) -1)]
               [else
                (let loop ([idx2 idx2])
                  (define idx3 (KVs-wrap (+ idx2 2)))
                  (cond
                    [(= -1 (sfxv-ref KVs idx3))
                     ;; Reached end of probing sequence. Move element from idx2 to idx.
                     (sfxv-set! KVs idx       (sfxv-ref KVs idx2))
                     (sfxv-set! KVs (+ idx 1) (sfxv-ref KVs (+ idx2 1)))
                     ;; And clear the original slot of the moved element.
                     (sfxv-set! KVs idx2 -1)
                     (sfxv-set! KVs (+ idx2 1) -1)]
                    [else (loop idx3)]))])
             (set-shm-fxhash-count! fxh (- n-keys 1))
             #true]
            [else
             (loop (KVs-wrap (+ idx 2)))]))))

;; Returns a fast (but unsafe) fxhash-ref specialized to the table.
(define (make-fxhash-ref fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys _ref*) fxh)
  (define ptr (shm-fxvector-ptr KVs))

  (define-syntax-rule (sfxv-ref _KVs idx)
    (ptr-ref ptr _int64 idx))

  (with-KVs-wrap-around KVs-wrap (n-bits)
    (with-fast-code get-code (seed n-bits)
      (let ([= unsafe-fx=]
            [+ unsafe-fx+]
            [fxlshift unsafe-fxlshift])
        (define (ref k)
          ;; Same as `hasher` but inlined. Saves a little.
          ;; Make sure to use the same seed! (and same function)
          (define code (get-code k))
          (let loop ([idx (fxlshift code 1)])
            (define k2 (sfxv-ref KVs idx))
            (cond
              [(= k k2) (sfxv-ref KVs (+ idx 1))] ; most common case, should be first
              [(= -1 k2) #false]
              [else
               ;; Increment with wrap-around
               (loop (KVs-wrap (+ idx 2)))])))
        ref))))

(define (shm-fxhash-ref fxh k)
  (unless (and (fixnum? k) (unsafe-fx>= k 0))
    (raise-argument-error 'shm-fxhash-ref "nonnegative fixnum?" k))
  ((shm-fxhash-ref* fxh) k))

(define (shm-fxhash-keys fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (for/list ([k (in-shm-fxvector KVs 0 #f 2)]
             #:unless (= -1 k))
    k))

(define (shm-fxhash-values fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (for/list ([k (in-shm-fxvector KVs 0 #f 2)]
             [v (in-shm-fxvector KVs 1 #f 2)]
             #:unless (= -1 k))
    v))

(define (shm-fxhash->list fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (for/list ([k (in-shm-fxvector KVs 0 #f 2)]
             [v (in-shm-fxvector KVs 1 #f 2)]
             #:unless (= -1 k))
    (cons k v)))

;; Returns the average number of linear-probing steps `shm-fxhash-ref` performs across stored keys.
(define (shm-fxhash-average-steps fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (define end (shm-fxvector-length KVs))
  (let loop ([idx 0] [cumu 0] [block-len 0])
    (cond
      [(= idx end)
       (/ cumu n-keys 1.)]
      [else
       (define k (sfxv-ref KVs idx))
       (if (= -1 k)
           (loop (+ idx 2) cumu 0)
           (loop (+ idx 2) (+ cumu block-len 1) (+ block-len 1)))])))

;================;
;=== Shm/fasl ===;
;================;

(struct shm-fxhash-faslable (seed n-bits KVs count) #:prefab)

(define (shm-fxhash->faslable fxh)
  (match-define (shm-fxhash seed n-bits KVs count ref*) fxh)
  (shm-fxhash-faslable seed n-bits KVs count))

(define (faslable->shm-fxhash ffxh)
  (match-define (shm-fxhash-faslable seed n-bits KVs count) ffxh)
  (define fxh (shm-fxhash seed n-bits KVs count #f))
  (set-shm-fxhash-ref*! fxh (make-fxhash-ref fxh))
  fxh)

;=====================;
;=== Shared memory ===;
;=====================;

;; Serializable structure to map a shm-fxhash that is already in shared memory.
(struct shm-fxhash-share (seed n-bits KVname count) #:prefab)

;; Returns a `shm-fxhash-share` that can be transmitted to another Racket process for `share->shm-fxhash`.
(define (shm-fxhash->share fxh)
  (match-define (shm-fxhash seed n-bits KVs n-keys ref*) fxh)
  (shm-fxhash-share seed n-bits (shm-fxvector-name KVs) n-keys))

;; Attach to an existing `shm-fxhash` in shared memory (see `shm-fxhash->share`).
(define (share->shm-fxhash share #:? [read-only? #false] #:? [unlink-on-exit? #false])
  (match-define (shm-fxhash-share seed n-bits KVname n-keys) share)
  (define KVs (get-shm-fxvector KVname #:read-only? read-only? #:unlink-on-exit? unlink-on-exit?))
  (define fxh (shm-fxhash seed n-bits KVs n-keys #f))
  (set-shm-fxhash-ref*! fxh (make-fxhash-ref fxh))
  fxh)

(define (close-shm-fxhash fxh)
  (close-shm-fxvector (shm-fxhash-KVs fxh)))

