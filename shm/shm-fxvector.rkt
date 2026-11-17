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
         (only-in racket/fixnum make-fxvector fxvector-length for/fxvector in-fxvector)
         ffi/unsafe
         racket/private/vector-wraps
         racket/performance-hint
         define2)

(provide shm-fxvector
         shm-fxvector?
         make-shm-fxvector
         get-shm-fxvector
         close-shm-fxvector
         shm-fxvector-length
         shm-fxvector-ref
         shm-fxvector-set!
         shm-fxvector-zero!
         shm-fxvector-copy!
         shm-fxvector-fill!
         shm-fxvector->fxvector
         fxvector->shm-fxvector
         in-shm-fxvector
         unsafe-shm-fxvector-length
         unsafe-shm-fxvector-set!
         unsafe-shm-fxvector-ref
         (rename-out (shm-ptr shm-fxvector-ptr) (shm-name shm-fxvector-name)))

;;; NOTICE: fixnums here are C fixnums, which have slightly larger domain than Racket's fixnums.
;;; We use _int64 as the base type.
;;; These are not Racket fixnums (which would require `_fixnum` as a ctype with `ptr-ref` and
;;; `ptr-set`, but this is very slow).
;;; This difference also means that there is no fxvector->cpointer for Racket's fxvectors. See:
;;; https://github.com/racket/racket/pull/2478

(define (shm-fxvector? sham)
  (and (shm? sham) (equal? _int64 (shm-ctype sham))))

(define (shm-fxvector #:? (unlink-on-exit? #t) . vals)
  (define sfxv (make-shm-fxvector (length vals) #:unlink-on-exit? unlink-on-exit?))
  (for ([x (in-list vals)]
        [i (in-naturals)])
    (shm-fxvector-set! sfxv i x))
  sfxv)

(define (make-shm-fxvector len [x 0] #:? (unlink-on-exit? #t))
  (define sfxv (make-shared-memory _int64 len #:unlink-on-exit? unlink-on-exit?))
  (unless (= 0 x)
    (shm-fxvector-fill! sfxv x))
  sfxv)

(define (get-shm-fxvector name #:? (read-only? #f) #:? (unlink-on-exit? #f))
  (get-shared-memory name _int64 #:read-only? read-only? #:unlink-on-exit? unlink-on-exit?))

(define unsafe-shm-fxvector-length shm-length)
(define shm-fxvector-length shm-length)

(define-inline (unsafe-shm-fxvector-ref  sfxv idx)   (ptr-ref  (shm-ptr sfxv) _int64 idx))
(define-inline (unsafe-shm-fxvector-set! sfxv idx v) (ptr-set! (shm-ptr sfxv) _int64 idx v))

(define (shm-fxvector-ref sfxv idx)
  (unless (< -1 idx (shm-length sfxv))
    (error 'shm-fxvector-ref "invalid index: ~a; shm-name: ~a" idx (shm-name sfxv)))
  (unsafe-shm-fxvector-ref sfxv idx))

(define (shm-fxvector-set! sfxv idx v)
  (unless (< -1 idx (shm-length sfxv))
    (error 'shm-fxvector-set! "invalid index: ~a; shm-name: ~a" idx (shm-name sfxv)))
  (unsafe-shm-fxvector-set! sfxv idx v))

(define (shm-fxvector-zero! sfxv)
  (memset (shm-ptr sfxv) 0 (shm-length sfxv) _int64))

(define-vector-wraps "shm-fxvector"
  "fixnum?"
  fixnum?
  shm-fxvector?
  shm-fxvector-length
  shm-fxvector-ref
  shm-fxvector-set!
  make-shm-fxvector
  unsafe-shm-fxvector-ref
  unsafe-shm-fxvector-set!
  unsafe-shm-fxvector-length
  in-shm-fxvector*
  in-shm-fxvector
  for/shm-fxvector
  for*/shm-fxvector
  _shm-fxvector-copy
  0
  check-shm-fxvector)

(define (shm-fxvector-copy! dest dest-start src [src-start 0] [src-end (shm-fxvector-length src)])
  (unless (shm-fxvector? src)
    (raise-argument-error 'shm-fxvector-copy! "shm-fxvector?" src))
  (unless (shm-fxvector? dest)
    (raise-argument-error 'shm-fxvector-copy! "shm-fxvector?" dest))
  (define src-len  (shm-fxvector-length src))
  (define dest-len (shm-fxvector-length dest))
  (define src-range (- src-end src-start))
  (define dest-max-range (- (shm-fxvector-length dest) dest-start))
  (unless (and (<= 0 src-start  src-end src-len)
               (<= 0 dest-start dest-len)
               (<= src-range    dest-max-range))
    (error 'shm-fxvector-copy!
           (string-append "invalid arguments\n"
                          " src-start: ~a src-end: ~a src-length: ~a\n"
                          " dest-start: ~a dest-length: ~a\n")
           src-start
           src-end
           src-len
           dest-start
           dest-len))
  (memcpy (shm-ptr dest) dest-start (shm-ptr src) src-start (- src-end src-start) _int64))

(define (shm-fxvector->fxvector sfxv)
  (for/fxvector #:length (shm-length sfxv) ([x (in-shm-fxvector sfxv)]) x))

(define (shm-fxvector-fill! sfxv x)
  (unless (shm-fxvector? sfxv)
    (raise-argument-error 'shm-fxvector-fill! "shm-fxvector?" sfxv))
  (unless (fixnum? x)
    (raise-argument-error 'shm-fxvector-fill! "fixnum?" x))

  (memfill (shm-ptr sfxv) x (shm-fxvector-length sfxv) _int64))

(define (fxvector->shm-fxvector fxv #:? [unlink-on-exit? #t])
  (define sfxv (make-shm-fxvector (fxvector-length fxv) #:unlink-on-exit? unlink-on-exit?))
  (for ([x (in-fxvector fxv)] [i (in-naturals)]) (unsafe-shm-fxvector-set! sfxv i x))
  sfxv)

(define (close-shm-fxvector sfxv)
  (unless (shm-fxvector? sfxv)
    (raise-argument-error 'close-shm-fxvector "shm-fxvector?" sfxv))
  (close-shm sfxv))
