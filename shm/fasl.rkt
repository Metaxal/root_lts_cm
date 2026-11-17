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

(require ffi/unsafe
         ffi/unsafe/cvector
         ffi/unsafe/port
         racket/fixnum
         racket/flonum
         "shared-memory.rkt"
         "shm-flvector.rkt"
         "shm-fxvector.rkt"
         "shm-fxhash.rkt"
         define2)

(provide fast-save
         fast-load
         mem-write
         mem-read)

;;; A variant of racket/fasl that can be more than 10x faster when reading/writing large arrays
;;; of flonums, cvectors, or shm vectors.
;;; The design is based on racket/fasl (Apache 2.0 / MIT).
;;; NOTICE: shm/fasl is NOT compatible with racket/fasl. Some features of racket/fasl
;;;  are not yet implemented.

(define (converters name types)
  (define (code->type b)
    (if (< b (vector-length types))
        (vector-ref types b)
        (error 'code->type "unknown ~a code: ~a" name b)))

  (define type->code
    (let ([h (for/hasheq ([t (in-vector types)] [i (in-naturals)]) (values t i))])
      (λ (t) (hash-ref h t (λ () (error (format "unknown ~a: ~a" name t)))))))

  (values code->type type->code))


;; At most 256 values. No versioning. Do not change this order, only append at the end.
;; NOTICE: Graph structure not supported (unlike racket/fasl)
(define types
  #(false
    true
    null
    void
    eof
    byte
    fixnum
    flonum
    bytes
    symbol
    string
    keyword
    list     ; only of types known to `types`
    pair     ; only of types known to `types`; for improper lists
    vector   ; only of types known to `types`
    fxvector ; slow because needs marshalling
    flvector ; fast load, no marshalling
    shm      ; fast load, in shared memory. Marshalling cost when used for ints.
    cvector  ; fast load via block memcpy
    prefab   ; only of types known to `types`
    shm-fxhash
    ;; Append types below:

    ))

(define-values (byte->type type->byte) (converters "type" types))

;; For shm vectors and cvectors. Do not change the order, only append below. At most 256.
(define ctypes
  (vector
   _int8 ; 0
   _sint8
   _uint8
   _int16
   _sint16
   _uint16
   _int32
   _sint32
   _uint32
   _int64
   _sint64
   _uint64
   _byte
   _sbyte
   _ubyte
   _wchar
   _word
   _sword
   _uword
   _short
   _sshort
   _ushort
   _int
   _sint
   _uint
   _long
   _slong
   _ulong
   _llong
   _sllong
   _ullong
   _intptr
   _sintptr
   _uintptr
   _size
   _ssize
   _ptrdiff
   _intmax
   _uintmax
   _fixnum
   _ufixnum
   _fixint
   _ufixint
   _float
   _double
   _double*
   _longdouble
   _stdbool
   _bool
   _void
   ;; Append new types below:
   ))

(define-values (byte->ctype ctype->byte) (converters "ctype" ctypes))


;; If `bytes-len` is #f, then only a simulation is run and the number of bytes 'written' is returned.
(define (mem-write v [ptr-dst #f] [bytes-len #f])

  (define ptr (ptr-add ptr-dst 0)) ; make a copy of the pointer, will be modified

  (define (n-bytes-written)
    (- (ptr-offset ptr) (ptr-offset ptr-dst)))

  (define (check-bytes-len len ctype)
    (when bytes-len
      (define more-bytes (* len (ctype-sizeof ctype)))
      (when (> (+ (n-bytes-written) more-bytes)
               bytes-len)
        (error "Number of bytes exceeded.\n allowed: ~a" bytes-len))))

  ;; Macro for fast-path based on ctype
  (define-syntax-rule (write-value ctype x)
    (begin
      (check-bytes-len 1 ctype)
      (when bytes-len (ptr-set! ptr ctype x)) ; No effective write if not bytes-len
      (ptr-add! ptr 1 ctype)))

  (define (write-type x)
    (write-value _byte (type->byte x)))

  (define-syntax-rule (write-block ptr-src ctype len)
    (begin
      (check-bytes-len len ctype)
      (when bytes-len (memcpy ptr 0 ptr-src 0 len ctype)) ; No effective write if not bytes-len
      (ptr-add! ptr len ctype)))

  (define (write-length len)
    (cond [(< len 255)
           ;; If the length of the underlying array is short, don't use too many bytes to store
           ;; the length.
           (write-value _byte len)]
          [(fixnum? len)
           ;; If the array has more than 255 elements, the length needs 9 bytes,
           ;; which is a fair ratio (no need for considering _int32 for example).
           (write-value _byte 255)
           (write-value _int64 len)]
          [else (error "not implemented")]))

  (define (write-bytes bts)
    (define len (bytes-length bts))
    (write-length len)
    (write-block bts _byte len))

  (define (write-string s)
    (write-bytes (string->bytes/utf-8 s)))

  ;; Racket fixnums and other values are 'marshalled' into C values
  (let loop ([v v])
    (cond
      [(eqv? v #false) (write-type 'false)]
      [(eqv? v #true)  (write-type 'true)]
      [(null? v)       (write-type 'null)]
      [(void? v)       (write-type 'void)]
      [(eof-object? v) (write-type 'eof)]
      [(and (exact-integer? v) (<= 0 v 255))
       (write-type 'byte)
       (write-value _byte v)]
      [(fixnum? v)
       (write-type 'fixnum)
       (write-value _int64 v)]
      [(flonum? v)
       (write-type 'flonum)
       (write-value _double v)]
      [(bytes? v)
       (write-type 'bytes)
       (write-bytes v)]
      [(string? v)
       (write-type 'string)
       (write-string v)]
      [(symbol? v)
       ;; NOTICE:  Does not distinguish between un/interned and unreadable (unlike racket/fasl)
       (write-type 'symbol)
       (write-string (symbol->string v))]
      [(keyword? v)
       (write-type 'keyword)
       (write-string (keyword->string v))]
      [(list? v)
       (write-type 'list)
       (write-length (length v))
       (for ([x (in-list v)]) (loop x))]
      [(pair? v)
       (write-type 'pair)
       (loop (car v))
       (loop (cdr v))]
      [(vector? v)
       (write-type 'vector)
       (write-length (vector-length v))
       (for ([x (in-vector v)]) (loop x))]
      [(fxvector? v)
       (write-type 'fxvector)
       (write-length (fxvector-length v))
       (for ([x (in-fxvector v)]) (write-value _int64 x))]
      [(flvector? v)
       (write-type 'flvector)
       (define len (flvector-length v))
       (write-length len)
       (write-block (flvector->cpointer v) _double len)]
      [(shm? v)
       (write-type 'shm)
       (define ctype (shm-ctype v))
       (write-value _byte (ctype->byte ctype))
       (define len (shm-length v))
       (write-length len)
       (write-block (shm-ptr v) ctype len)]
      [(cvector? v)
       (write-type 'cvector)
       (define ctype (cvector-type v))
       (write-value _byte (ctype->byte ctype))
       (define len (cvector-length v))
       (write-length len)
       (write-block (cvector-ptr v) ctype len)]
      [(and (struct? v)
            (prefab-struct-key v))
       =>
       (λ (key)
         (write-type 'prefab)
         (define vec (struct->vector v))
         (loop key)
         (write-length (- (vector-length vec) 1))
         (for ([x (in-vector vec 1)]) (loop x)))]
      [(shm-fxhash? v)
       (write-type 'shm-fxhash)
       (loop (shm-fxhash->faslable v))]
      [else (error "cannot write value:" v)]))

  (n-bytes-written))

;; Restores serialized values from `ptr-src` (including `shm-flvector` / `shm-fxvector` / `shm`).
;; If `bytes-len` is provided, checks ensure that no more than `bytes-len` bytes are read.
(define (mem-read ptr-src #:? [bytes-len #f])
  (define ptr (ptr-add ptr-src 0))

  (define (n-bytes-read)
    (- (ptr-offset ptr) (ptr-offset ptr-src)))

  (define (check-bytes-len len ctype)
    (when bytes-len
      (define more-bytes (* len (ctype-sizeof ctype)))
      (when (> (+ (n-bytes-read) more-bytes)
               bytes-len)
        (error "Number of bytes exceeded.\n allowed: ~a" bytes-len))))

  ;; Macro for fast-path based on ctype
  (define-syntax-rule (read-value ctype)
    (let ()
      (check-bytes-len 1 ctype)
      (define v (ptr-ref ptr ctype))
      (ptr-add! ptr 1 ctype)
      v))

  ;; Macro for fast-path based on ctype
  (define-syntax-rule (read-block ptr-dst ctype len)
    (begin
      (check-bytes-len len ctype)
      (memcpy ptr-dst 0 ptr 0 len ctype)
      (ptr-add! ptr len ctype)))

  (define (read-length)
    (define x (read-value _byte))
    (define len
      (if (= x 255)
          (read-value _int64)
          x))
    (when (< len 0)
      (error 'mem-read "Invalid negative length in fasl stream: ~a" len))
    len)

  (define (read-bytes)
    (define len (read-length))
    (define bts (make-bytes len))
    (read-block bts _byte len)
    bts)

  (define (read-string)
    ;; This could be sped up if all ASCII. See racket/fasl.
    (bytes->string/utf-8 (read-bytes)))

  (let loop ()
    (define type (byte->type (read-value _byte)))
    (case type
      [(false) #false]
      [(true)  #true]
      [(null)  '()]
      [(void)  (void)]
      [(eof)   eof]
      [(byte)   (read-value _byte)]
      [(fixnum) (read-value _int64)]
      [(flonum) (read-value _double)]
      [(bytes)  (read-bytes)]
      [(string) (read-string)]
      [(symbol) (string->symbol (read-string))]
      [(keyword) (string->keyword (read-string))]
      [(list)
       (define len (read-length))
       (for/list ([_i (in-range len)]) (loop))]
      [(pair)
       (cons (loop) (loop))]
      [(vector)
       (define len (read-length))
       (for/vector #:length len ([_i (in-range len)]) (loop))]
      [(fxvector)
       (define len (read-length))
       ;; fxvectors must be translated from C ints to racket fixnums, so we can't use read-block
       (for/fxvector #:length len ([_i (in-range len)]) (read-value _int64))]
      [(flvector)
       (define len (read-length))
       (define vec (make-flvector len))
       (read-block (flvector->cpointer vec) _double len)
       vec]
      [(shm)
       (define ctype (byte->ctype (read-value _byte)))
       (define len (read-length))
       (define vec
         (cond
           [(equal? ctype _int64)  (make-shm-fxvector len)]
           [(equal? ctype _double) (make-shm-flvector len)]
           [else (make-shared-memory ctype len)]))
       (read-block (shm-ptr vec) ctype len)
       vec]
      [(cvector)
       (define ctype (byte->ctype (read-value _byte)))
       (define len (read-length))
       (define vec (make-cvector ctype len))
       (read-block (cvector-ptr vec) ctype len)
       vec]
      [(prefab)
       (define key (loop))
       (define len (read-length))
       (apply make-prefab-struct key (for/list ([_i (in-range len)]) (loop)))]
      [(shm-fxhash)
       (faslable->shm-fxhash (loop))]
      [else
       (error "unknown type:" type)])))

;; f : path-string?
;; exists, permissions, replace-permissions?: see `open-output-file`
;; Saves the Racket object `obj` into the file `f` using `mem-write`.
(define (fast-save obj f #:? [exists 'error] #:? [permissions #o600] #:? [replace-permissions? #f])
  (define n-bytes (mem-write obj)) ; dry run
  (define-values (in out)
    (open-input-output-file f
                            #:exists exists
                            #:permissions permissions
                            #:replace-permissions? replace-permissions?))
  (define ptr #f)
  (dynamic-wind
   void
   (λ ()
     (define fd (unsafe-port->file-descriptor out))
     (ftruncate fd n-bytes)
     (set! ptr
           (mmap #:file-descriptor fd
                 #:length n-bytes
                 #:prot-flags '(PROT_READ PROT_WRITE)
                 #:flags 'MAP_SHARED)) ; Important to ensure we write to the file
     (mem-write obj ptr n-bytes)
     (when ptr
       (msync ptr n-bytes '(MS_SYNC))))
   (λ ()
     (when ptr
       (munmap ptr n-bytes)
       (set! ptr #f))
     (close-input-port in)
     (close-output-port out)))) ; also closes file descriptor

(define (fast-load f)
  (define in (open-input-file f))
  (define ptr #f)
  (define n-bytes 0)
  (dynamic-wind
   void
   (λ ()
     (set! n-bytes (file-size f))
     (when (<= n-bytes 0)
       (error 'fast-load "cannot load from empty file: ~a" f))
     (define fd (unsafe-port->file-descriptor in))
     (set! ptr
           (mmap #:file-descriptor fd
                 #:length n-bytes
                 #:prot-flags '(PROT_READ)
                 #:flags 'MAP_SHARED))
     (mem-read ptr #:bytes-len n-bytes))
   (λ ()
     (when ptr
       (munmap ptr n-bytes)
       (set! ptr #f))
     (close-input-port in)))) ; also closes file descriptor
