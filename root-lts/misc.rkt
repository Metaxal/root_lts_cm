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

(require (for-syntax racket/base syntax/parse)
         racket/dict
         racket/format
         racket/list
         racket/file
         racket/path
         racket/sequence
         "from-lts-cm/byte-board.rkt"
         "from-lts-cm/misc.rkt"
         define2)

(provide (all-defined-out))

;; Just like 'id, but ensures that `id` is bound, and raises a syntax error otherwise.
;; Useful in particular for `collect-contexts-id` arguments.
(define-syntax-rule (id->symbol id)
  (car (cons 'id id)))

;; Very simple and useful hygienic threading macro
(define-syntax-rule (with it expr ... expr-end)
  (let* ([it expr] ...) expr-end))

;; Useful within `map`
(define ((key-ref key [default (λ () (error "key not found" key))]) dico)
  (if (procedure? key)
      (key dico)
      (dict-ref dico key default)))

;; If `max` is provided, than `n` and `total` are formatted with fixed length with the number of
;; digits of `max`
(define (format-ratio n total #:max [n-max #f])
  (cond
    [n-max
     (define width (+ 1 (inexact->exact (floor (log (max 1 n-max) 10)))))
     (format "~a/~a (~a%)"
             (~a n     #:min-width width #:align 'right)
             (~a total #:min-width width #:align 'right)
             (if (= total 0)
                 "100.0"
                 (~r (/ (* 100. n) total) #:precision '(= 1) #:min-width 5)))]
    [else
     (format "~a/~a (~a%)"
             n
             total
             (if (= total 0) "100.0" (~r (/ (* 100. n) total) #:precision '(= 1))))]))

;; Tests for `format-ratio`.
(module+ test
  (require rackunit)
  (check-equal? (format-ratio 0 0) "0/0 (100.0%)")
  (check-equal? (format-ratio 1 3) "1/3 (33.3%)")
  (check-equal? (format-ratio 2 3) "2/3 (66.7%)"))

(define (list->cumul-list l)
  (for/fold ([cumu 0]
             [res '()]
             #:result (reverse res))
            ([x (in-list l)])
    (define new-cumu (+ cumu x))
    (values new-cumu (cons new-cumu res))))

;; Parameterizes the call to `(thunk)` with a new pseudo-random generator if not `#f`.
;; seed: (or/c #f natural0)
(define (call-with-random-seed seed thunk)
  (cond [seed
         (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
           (random-seed seed)
           (thunk))]
        [else (thunk)]))

;=======================;
;=== Files and Paths ===;
;=======================;

(define (existing-file? f)
  (and (path-string? f) (file-exists? f)))

(define (false-or-existing-file? f)
  (or (not f) (existing-file? f)))

(module+ test
  (let ([tmp (make-temporary-file "misc-file-test-~a")])
    (dynamic-wind
      void
      (λ ()
        (check-true (existing-file? tmp))
        (check-true (existing-file? (path->string tmp)))
        (check-false (existing-file? #f))
        (check-false (existing-file? 42))
        (check-true (false-or-existing-file? #f))
        (check-true (false-or-existing-file? tmp))
        (check-false (false-or-existing-file? 42)))
      (λ ()
        (when (file-exists? tmp) (delete-file tmp))))
    (check-false (existing-file? tmp))
    (check-false (false-or-existing-file? tmp))))

;; Like `write-to-file`, but `thunk` is not called if the data cannot be written to file.
;; exists: (or/c 'error 'append 'truncate 'replace 'truncate/replace 'skip)
;; If `'skip`, no error is produced and the file is not modified.
(define (write-thunk-to-file thunk fpath #:? [exists 'error])
  (assert (procedure-arity-includes? thunk 0))
  (make-directory* (path-only fpath))
  (define fexists? (file-exists? fpath))
  (printf "Destination file: ~a\n" (path-string->string fpath))
  (cond
    [(and fexists? (eq? exists 'skip))
     (displayln "File already exists. Skipping.")]
    [(and fexists? (eq? exists 'error))
     (write-to-file #f fpath #:exists 'error)] ; fake data to raise the original exception
    [else
     (define data (thunk))
     (when (file-exists? fpath)
       (println "File already exists. Overwriting."))
     (write-to-file data fpath #:exists 'replace)]))

;================;
;=== Segments ===;
;================;

;; Partitions a total length `len` into `n-segments` sub-segments.
;; It returns a sequence of `(start end)` pairs, where `start` is inclusive and `end` is exclusive.
;; The segments are distributed as evenly as possible; if `len` is not perfectly divisible by
;; `n-segments`, the remainder is distributed by making the first `rem` segments one unit longer than
;; the others.
;; Raises an error if `n-segments` is greater than `len`.
;; To be used in a `for` loop or with `sequence->list` for example.
(define (in-segments len n-segments)
  (define-values (segment-len rem) (quotient/remainder len n-segments))
  (define start-no-rem (* (+ 1 segment-len) rem))
  (define (get-end start)
    (+ start segment-len (if (< start start-no-rem) 1 0)))
  (unless (<= n-segments len)
    (raise-argument-error 'in-segments "(<= n-segments len)" (list '<= n-segments len)))
  (make-do-sequence
   (λ () (values (λ (start) ; pos -> element
                   (values start (get-end start)))
                 get-end ; pos -> next pos
                 0 ; init pos
                 (λ (start) (< start len)) ; continue?
                 (λ _ #t)
                 (λ _ #t)))))

(module+ test
  (require rackunit)
  (check-equal? (for/list ([(start end) (in-segments 50 7)]) (list start end))
                '((0 8) (8 15) (15 22) (22 29) (29 36) (36 43) (43 50)))
  (check-equal? (sequence->list (in-values-sequence (in-segments 49 7)))
                '((0 7) (7 14) (14 21) (21 28) (28 35) (35 42) (42 49)))
  (check-equal? (sequence->list (in-values-sequence (in-segments 2 1)))
                '((0 2)))
  (check-equal? (sequence->list (in-values-sequence (in-segments 2 2)))
                '((0 1) (1 2)))
  (let ()
    (define n-problems 100)
    (define n-segs 31)
    (define segs
      (for/list ([(start end) (in-segments n-problems n-segs)])
        (list start end)))
    (check-equal? (length segs) n-segs)
    (check-equal? (last segs) '(97 100))))

;==============================;
;=== Fast Relative Tiling   ===;
;==============================;

;; Compile-time unrolled drop-in macro for `board-relative-tiling/collect`.
;; Supports either a single tiling via `#:row-dist`, `#:col-dist`, `#:row-span`, `#:col-span`
;; (integer literals) or multiple tilings on the same board/center via
;; `#:tilings ([row-dist col-dist row-span col-span] ...)`:
;; - Reads every cell in the bounding window at most once into an immutable binding.
;; - Deduplicates horizontal `col-span` strips across overlapping tiles and across tilings.
;; - Uses standard `+` / `*` arithmetic (~5x-9x faster than runtime `board-relative-tiling/collect`).
(define-syntax (board-relative-tiling/collect* stx)
  (define-syntax-class tiling-spec
    (pattern [rdist:nat cdist:nat rspan:nat cspan:nat]))
  (syntax-parse stx
    [(_ brd-expr:expr
        (~alt (~once (~seq #:collect! collect-expr:expr))
              (~once (~seq #:row row-expr:expr))
              (~once (~seq #:col col-expr:expr))
              (~optional (~seq #:max-value maxv-expr:expr))
              (~optional (~seq #:pad-value padv-expr:expr))
              (~optional (~seq #:tilings (tspec:tiling-spec ...+)))
              (~optional (~seq #:row-dist rdist:nat))
              (~optional (~seq #:col-dist cdist:nat))
              (~optional (~seq #:row-span rspan:nat))
              (~optional (~seq #:col-span cspan:nat))) ...)
     (when (and (attribute tspec)
                (or (attribute rdist) (attribute cdist) (attribute rspan) (attribute cspan)))
       (raise-syntax-error 'board-relative-tiling/collect*
                           "cannot combine #:tilings with #:row-dist/#:col-dist/#:row-span/#:col-span"
                           stx))
     (define tilings
       (if (attribute tspec)
           (for/list ([rd (in-list (syntax->list #'(tspec.rdist ...)))]
                      [cd (in-list (syntax->list #'(tspec.cdist ...)))]
                      [rs (in-list (syntax->list #'(tspec.rspan ...)))]
                      [cs (in-list (syntax->list #'(tspec.cspan ...)))])
             (list (syntax-e rd) (syntax-e cd) (syntax-e rs) (syntax-e cs)))
           (let* ([rd (if (attribute rdist) (syntax-e #'rdist) 1)]
                  [cd (if (attribute cdist) (syntax-e #'cdist) rd)]
                  [rs (if (attribute rspan) (syntax-e #'rspan) 2)]
                  [cs (if (attribute cspan) (syntax-e #'cspan) rs)])
             (list (list rd cd rs cs)))))
     (for ([t (in-list tilings)])
       (define rd (list-ref t 0))
       (define cd (list-ref t 1))
       (define rs (list-ref t 2))
       (define cs (list-ref t 3))
       (when (or (<= rs 0) (<= cs 0) (> rs (+ (* 2 rd) 1)) (> cs (+ (* 2 cd) 1)))
         (raise-syntax-error 'board-relative-tiling/collect*
                             "invalid positive span exceeding window size (2*dist + 1)"
                             stx)))
     (define unique-cspans
       (sort (hash-keys (for/hash ([t (in-list tilings)]) (values (list-ref t 3) #t))) <))
     (define needed-cells (make-hash))
     (define needed-strips (make-hash))
     (for ([t (in-list tilings)])
       (define rd (list-ref t 0))
       (define cd (list-ref t 1))
       (define rs (list-ref t 2))
       (define cs (list-ref t 3))
       (for* ([tr (in-range (- rd) (+ (- rd rs) 2))]
              [tc (in-range (- cd) (+ (- cd cs) 2))]
              [dr (in-range tr (+ tr rs))])
         (hash-ref! needed-strips (list dr tc cs) (λ () (datum->syntax stx (gensym "strip"))))
         (for ([dc (in-range tc (+ tc cs))])
           (hash-ref! needed-cells (cons dr dc) (λ () (datum->syntax stx (gensym "x")))))))
     (define all-dcs
       (sort (hash-keys (for/hash ([rc (in-hash-keys needed-cells)]) (values (cdr rc) #t))) <))
     (define all-drs
       (sort (hash-keys (for/hash ([rc (in-hash-keys needed-cells)]) (values (car rc) #t))) <))
     (define col-id-ht    (for/hash ([dc (in-list all-dcs)])       (values dc (datum->syntax stx (gensym "col")))))
     (define cok-id-ht    (for/hash ([dc (in-list all-dcs)])       (values dc (datum->syntax stx (gensym "cok")))))
     (define rbase-id-ht  (for/hash ([cs (in-list unique-cspans)]) (values cs (datum->syntax stx (gensym "rbase")))))
     (define pstrip-id-ht (for/hash ([cs (in-list unique-cspans)]) (values cs (datum->syntax stx (gensym "pstrip")))))
     (with-syntax
         ([maxv-e (if (attribute maxv-expr) #'maxv-expr #'255)]
          [padv-e (if (attribute padv-expr) #'padv-expr #'maxv)]
          [(span-const-defs ...)
           (for/list ([cs (in-list unique-cspans)])
             (define rb-expr
               (for/fold ([acc #'1]) ([_ (in-range cs)])
                 (if (equal? (syntax-e acc) 1) #'base #`(* base #,acc))))
             (define ps-expr
               (for/fold ([acc #'0]) ([_ (in-range cs)])
                 (if (equal? (syntax-e acc) 0) #'pad #`(+ (* base #,acc) pad))))
             (with-syntax ([rb-id (hash-ref rbase-id-ht cs)]
                           [ps-id (hash-ref pstrip-id-ht cs)]
                           [rbe rb-expr]
                           [pse ps-expr])
               #'(begin (define rb-id rbe) (define ps-id pse))))]
          [(col-defs ...)
           (for/list ([dc (in-list all-dcs)])
             (with-syntax ([c-id (hash-ref col-id-ht dc)]
                           [cok-id (hash-ref cok-id-ht dc)]
                           [offset dc])
               #'(begin
                   (define c-id (+ col0 offset))
                   (define cok-id (< -1 c-id n-cols)))))]
          [(row-defs ...)
           (for/list ([dr (in-list all-drs)])
             (define row-dcs
               (sort (for/list ([rc (in-hash-keys needed-cells)] #:when (= (car rc) dr)) (cdr rc)) <))
             (define row-strips
               (sort (for/list ([(k sid) (in-hash needed-strips)] #:when (= (car k) dr)) (cons k sid))
                     (λ (a b)
                       (or (< (cadar a) (cadar b))
                           (and (= (cadar a) (cadar b)) (< (caddar a) (caddar b)))))))
             (with-syntax ([offset dr]
                           [(s-id ...) (map cdr row-strips)]
                           [(pstrip-val ...)
                            (for/list ([rs (in-list row-strips)])
                              (hash-ref pstrip-id-ht (caddar rs)))]
                           [(x-id ...)
                            (for/list ([dc (in-list row-dcs)])
                              (hash-ref needed-cells (cons dr dc)))]
                           [(c-id ...)
                            (for/list ([dc (in-list row-dcs)])
                              (hash-ref col-id-ht dc))]
                           [(cok-id ...)
                            (for/list ([dc (in-list row-dcs)])
                              (hash-ref cok-id-ht dc))]
                           [(s-expr ...)
                            (for/list ([rs (in-list row-strips)])
                              (define tc (cadar rs))
                              (define cs (caddar rs))
                              (for/fold ([acc #'0]) ([dc (in-range tc (+ tc cs))])
                                (define xid (hash-ref needed-cells (cons dr dc)))
                                (if (equal? (syntax-e acc) 0)
                                    xid
                                    #`(+ (* base #,acc) #,xid))))])
               #'(define-values (s-id ...)
                   (let ([r (+ row0 offset)])
                     (if (< -1 r n-rows)
                         (let* ([r-off (* r n-cols)]
                                [x-id (if cok-id (bytes-ref bts (+ r-off c-id)) pad)] ...)
                           (values s-expr ...))
                         (values pstrip-val ...))))))]
          [(tile-collects ...)
           (for*/list ([t (in-list tilings)]
                       #:do [(define rd (list-ref t 0))
                             (define cd (list-ref t 1))
                             (define rs (list-ref t 2))
                             (define cs (list-ref t 3))
                             (define rb-id (hash-ref rbase-id-ht cs))]
                       [tr (in-range (- rd) (+ (- rd rs) 2))]
                       [tc (in-range (- cd) (+ (- cd cs) 2))])
             (define horner
               (for/fold ([acc #'0]) ([dr (in-range tr (+ tr rs))])
                 (define sid (hash-ref needed-strips (list dr tc cs)))
                 (if (equal? (syntax-e acc) 0) sid #`(+ (* #,rb-id #,acc) #,sid))))
             #`(collect! #,horner))])
       #'(let* ([brd brd-expr]
                [row0 row-expr]
                [col0 col-expr]
                [collect! collect-expr]
                [maxv maxv-e]
                [pad padv-e]
                [base (+ maxv 1)]
                [bts (board-vec brd)]
                [n-rows (board-n-rows brd)]
                [n-cols (board-n-cols brd)])
           span-const-defs ...
           col-defs ...
           row-defs ...
           tile-collects ...
           (void)))]))

(module+ test
  (let ()
    (define brd
      (list->board (for/list ([i (in-range 63)]) (modulo (* i 7) 4)) 9))
    (for* ([r '(-1 0 3 6 7)]
           [c '(-1 0 4 8 9)])
      ;; 5x5 window with 3x3 tiles (POLO-19)
      (define ref-5x5 '())
      (define fast-5x5 '())
      (board-relative-tiling/collect brd #:collect! (λ (x) (set! ref-5x5 (cons x ref-5x5)))
                                     #:row r #:col c #:row-dist 2 #:col-dist 2
                                     #:row-span 3 #:col-span 3 #:max-value 3 #:pad-value 2)
      (board-relative-tiling/collect* brd #:collect! (λ (x) (set! fast-5x5 (cons x fast-5x5)))
                                      #:row r #:col c #:row-dist 2 #:col-dist 2
                                      #:row-span 3 #:col-span 3 #:max-value 3 #:pad-value 2)
      (check-equal? fast-5x5 ref-5x5)

      ;; Multi-tiling (Sokoban's 6 tilings in a single pass)
      (define ref-multi '())
      (define fast-multi '())
      (for ([t '((4 4 3 3) (3 2 4 2) (2 3 2 4) (2 2 2 2) (1 1 1 2) (1 1 2 1))])
        (board-relative-tiling/collect brd #:collect! (λ (x) (set! ref-multi (cons x ref-multi)))
                                       #:row r #:col c
                                       #:row-dist (list-ref t 0) #:col-dist (list-ref t 1)
                                       #:row-span (list-ref t 2) #:col-span (list-ref t 3)
                                       #:max-value 7 #:pad-value 4))
      (board-relative-tiling/collect* brd #:collect! (λ (x) (set! fast-multi (cons x fast-multi)))
                                      #:row r #:col c #:max-value 7 #:pad-value 4
                                      #:tilings ([4 4 3 3] [3 2 4 2] [2 3 2 4]
                                                 [2 2 2 2] [1 1 1 2] [1 1 2 1]))
      (check-equal? fast-multi ref-multi)

      ;; Default parameters (3x3 window with 2x2 tiles)
      (define ref-def '())
      (define fast-def '())
      (board-relative-tiling/collect brd #:collect! (λ (x) (set! ref-def (cons x ref-def)))
                                     #:row r #:col c)
      (board-relative-tiling/collect* brd #:collect! (λ (x) (set! fast-def (cons x fast-def)))
                                      #:row r #:col c)
      (check-equal? fast-def ref-def))))
