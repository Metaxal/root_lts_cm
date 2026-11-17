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

(require (for-syntax racket/base)
         "shared-memory.rkt"
         (only-in racket/flonum make-flvector flvector-length)
         ffi/unsafe
         racket/private/vector-wraps
         racket/performance-hint
         define2)

;;; Racket already has a `shared-flvector` for places, so we use `shm-flvector` to avoid ambiguity.

(provide
 shm-flvector
 shm-flvector?
 make-shm-flvector
 get-shm-flvector
 close-shm-flvector
 shm-flvector-length
 shm-flvector-ref
 shm-flvector-set!
 unsafe-shm-flvector-length
 unsafe-shm-flvector-ref
 unsafe-shm-flvector-set!
 shm-flvector-zero!
 shm-flvector-copy!
 flvector-as-shm-flvector
 shm-flvector->flvector
 flvector->shm-flvector
 in-shm-flvector
 for/shm-flvector
 for*/shm-flvector
 (rename-out [shm-ptr  shm-flvector-ptr]
             [shm-name shm-flvector-name]))

(define (shm-flvector? sham)
  (and (shm? sham)
       (equal? _double (shm-ctype sham))))

(define (shm-flvector #:? [unlink-on-exit? #true] . vals)
  (define sflv (make-shm-flvector (length vals) #:unlink-on-exit? unlink-on-exit?))
  (for ([x (in-list vals)] [i (in-naturals)])
    (shm-flvector-set! sflv i x))
  sflv)

(define (make-shm-flvector len #:? [unlink-on-exit? #true])
  (make-shared-memory _double len #:unlink-on-exit? unlink-on-exit?))

(define (get-shm-flvector name #:? [read-only? #false] #:? [unlink-on-exit? #false])
  (get-shared-memory name _double #:read-only? read-only? #:unlink-on-exit? unlink-on-exit?))

;; Not particularly unsafe since shm-length is struct-based (but doesn't check _double ctype)
(define unsafe-shm-flvector-length shm-length)
(define shm-flvector-length shm-length)

;; Explicit `_double` ctype in `ptr-ref` avoids boxing/dispatch overhead (~10x faster).
(define-inline (unsafe-shm-flvector-ref sflv idx)
  (ptr-ref (shm-ptr sflv) _double idx))

(define-inline (unsafe-shm-flvector-set! sflv idx v)
  (ptr-set! (shm-ptr sflv) _double idx v))

(define (shm-flvector-ref sflv idx)
  ;; This check also takes care of ptr=#f (implies length=0).
  ;; Calling shm-length also checks that sflv is a shm struct.
  (unless (< -1 idx (shm-length sflv))
    (error 'shm-flvector-ref "invalid index: ~a; shm-name: ~a" idx (shm-name sflv)))
  (unsafe-shm-flvector-ref sflv idx))

(define (shm-flvector-set! sflv idx v)
  ;; This check also takes care of ptr=#f (implies length=0).
  ;; Calling shm-length also takes care of checking that sflv is shm-flvector.
  (unless (< -1 idx (shm-length sflv))
    (error 'shm-flvector-set! "invalid index: ~a; shm-name: ~a" idx (shm-name sflv)))
  (unsafe-shm-flvector-set! sflv idx v))

(define (shm-flvector-zero! sflv)
  (memset (shm-ptr sflv) 0 (shm-length sflv) _double))

(define-vector-wraps "shm-flvector"
  "flonum?" flonum?
  shm-flvector? shm-flvector-length shm-flvector-ref shm-flvector-set! make-shm-flvector
  unsafe-shm-flvector-ref unsafe-shm-flvector-set! unsafe-shm-flvector-length
  in-shm-flvector* ; new binding
  in-shm-flvector ; new binding
  for/shm-flvector ; new binding
  for*/shm-flvector ; new binding
  _shm-flvector-copy ; new binding; overridden with memcpy below
  0.0
  check-shm-flvector)

;; Like `vector-copy!` but for shm-flvectors.
;; To copy from/to flvectors, turn the flvector into a shm-flvector using `flvector-as-shm-flvector`.
;; See also `shm-flvector->flvector` and `flvector->shm-flvector`.
(define (shm-flvector-copy! dest dest-start src [src-start 0] [src-end (shm-flvector-length src)])
  (unless (shm-flvector? src)
    (raise-argument-error 'shm-flvector-copy! "shm-flvector?" src))
  (unless (shm-flvector? dest)
    (raise-argument-error 'shm-flvector-copy! "shm-flvector?" dest))
  (define  src-len (shm-flvector-length src))
  (define dest-len (shm-flvector-length dest))
  (define src-range (- src-end src-start))
  (define dest-max-range (- (shm-flvector-length dest) dest-start))
  (unless (and (<= 0  src-start  src-end  src-len)
               (<= 0 dest-start          dest-len)
               (<= src-range dest-max-range))
    (error 'shm-flvector-copy!
           (string-append "invalid arguments\n"
                          " src-start: ~a src-end: ~a src-length: ~a\n"
                          " dest-start: ~a dest-length: ~a\n")
           src-start src-end src-len
           dest-start dest-len))

  (memcpy (shm-ptr dest) dest-start (shm-ptr src) src-start (- src-end src-start) _double))

;; Returns a copy, in non-shared memory
(define (shm-flvector->flvector sflv)
  (define flv (make-flvector (shm-length sflv)))
  (define src (flvector-as-shm-flvector flv)) ; temporarily
  (shm-flvector-copy! src 0 sflv)
  flv)

;; Returns a copy of flv, in shared memory.
(define (flvector->shm-flvector flv)
  (define dest (make-shm-flvector (flvector-length flv)))
  (define src (flvector-as-shm-flvector flv))
  (shm-flvector-copy! dest 0 src)
  dest)

(define (close-shm-flvector sflv)
  (unless (shm-flvector? sflv)
    (raise-argument-error 'close-shm-flvector "shm-flvector?" sflv))
  (unless (flvector+shm? sflv)
    (close-shm sflv)))

;; This struct ensures that the original flvector is not GC'ed
;; before the shm-flvector is GC'ed, otherwise we may end up with
;; invalid memory references.
(struct flvector+shm shm (orig-flvector))

;; Make a standard Racket flvector behave like a shm-flvector (same interface):
;; The data is *not* copied, so assignments to the shm-flvector are
;; reflected in the original flvector.
;; However, the 'shm-flvector' cannot be shared across processes
;; (because the memory it was allocated in originally is not in the shared space).
;; Both the flvector and the returned shm-flvector can still be used, and they share
;; the same data.
;; IMPORTANT: `close-shm` should NOT be called on the returned shm-flvector,
;;   but calling close-shm-flvector is safe (but does nothing).
(define (flvector-as-shm-flvector flv)
  (define ptr (flvector->cpointer flv))
  (define len (flvector-length flv))
  (define n-bytes (* len (ctype-sizeof _double)))
  ;; All the shm mappings are still available, but keeping the original flvector
  ;; prevents premature GC'ing.
  (flvector+shm #f ptr n-bytes _double len #;made?: #false #;orig-flvector flv))
