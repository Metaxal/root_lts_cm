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
         racket/set
         racket/dict
         "../shm-fxhash.rkt")

(module+ test
  (begin

    (test-case "shm-fxhash-remove!"
      (define fxh (make-shm-fxhash '()))
      (shm-fxhash-set! fxh 10 100) ; Key 10, Value 100
      (shm-fxhash-set! fxh 11 101) ; Key 11, Value 101 (likely probes after 10)
      (shm-fxhash-set! fxh 12 102) ; Key 12, Value 102 (likely probes after 11)

      ;; Initial state: 3 elements
      (check-equal? (shm-fxhash-count fxh) 3)
      (check-equal? (length (shm-fxhash->list fxh)) 3)

      ;; Remove the middle element (key 11).
      ;; This should cause key 12 to be moved to key 11's old slot.
      (shm-fxhash-remove! fxh 11)

      ;; After removal, the count should be 2.
      (check-equal? (shm-fxhash-count fxh) 2)

      (check-equal? (length (shm-fxhash->list fxh)) 2
                    "Expected 2 elements after removal, but found more")

      ;; Verify the actual content (order might vary)
      (define current-list (shm-fxhash->list fxh))
      (check member '(10 . 100) current-list)
      (check member '(12 . 102) current-list)
      (check-false (member '(11 . 101) current-list))
      (check-false (shm-fxhash-ref fxh 11))
      (close-shm-fxhash fxh))

    (test-case "hash-code equivalence"
      ;; Safe (but slow) version of hash-code
      (define (safe-hash-code seed n-bits)
        (define w (integer-length seed))
        (define w-m (max 0 (- w n-bits)))
        (define code-mask (- (expt 2 n-bits) 1))
        (let ([fxand bitwise-and]
              [fxrshift (λ (x n) (arithmetic-shift x (- n)))]
              [fxlshift arithmetic-shift])
          (λ (k)
            (fxand (fxrshift (* seed k) w-m) code-mask))))

      ;; Check that the fast version is equivalent to the safe (and slow) version
      ;; Tables of more than 2^50 entries seem unreasonable
      (for* ([n-bits (list* 0 1 (build-list 10 (λ _ (random 50))))]
             [i 5])
        (define k (hashint-random-seed))
        (define seed (hashint-random-seed))
        (define safe-code ((safe-hash-code seed n-bits) k))
        (define code
          (with-fast-code get-code (seed n-bits)
            (get-code k)))
        (check-equal? code safe-code)))

    (test-case "basic functionality and sharing"
      (define fxh (make-shm-fxhash (map cons '(0 1 2 3 4) '(1974 1973 1977 1975 1972))
                                   #:seed 3450755153 #:more-bits 2))
      (check set=?
             (shm-fxhash-keys fxh)
             '(0 1 2 3 4))
      (check set=?
             (shm-fxhash-values fxh)
             '(1974 1973 1977 1975 1972))

      ;; Share in memory
      (define info (shm-fxhash->share fxh))
      (define fxh2 (share->shm-fxhash info))
      (check set=? (shm-fxhash-keys fxh2) '(0 1 2 3 4))
      (check set=? (shm-fxhash-values fxh2) '(1974 1973 1977 1975 1972))
      (close-shm-fxhash fxh2)

      (close-shm-fxhash fxh))

    (test-case "make-shm-fxhash no-exn"
      (check-not-exn
       (λ () (define fxh (make-shm-fxhash (map cons '(0 1 2 3 4) '(1974 1973 1977 1975 1972))
                                          #:seed 3450755153 #:more-bits 2))
         (close-shm-fxhash fxh))))

    (test-case "make-shm-fxhash with various inputs"
      (define ctxs '(0 2 4 1 3))
      (define rows '(1974 1977 1972 1973 1975))
      (check-not-exn (λ () (define fxh (make-shm-fxhash (map cons ctxs rows)))
                       (close-shm-fxhash fxh))))

    (test-case "remove and set operations"
      (define fxh (make-shm-fxhash (map cons '(1 2 3) '(-1 -2 -3))))
      (check-equal? (shm-fxhash-count fxh) 3)
      (check-equal? (shm-fxhash-ref fxh 2) -2)
      (check-false (shm-fxhash-remove! fxh 4)) ; doesn't exist
      (check-equal? (shm-fxhash-count fxh) 3)
      (check-true (shm-fxhash-remove! fxh 2))
      (check-equal? (shm-fxhash-count fxh) 2)
      (check-equal? (shm-fxhash-ref fxh 2) #f)
      (shm-fxhash-set! fxh 2 -22)
      (check-equal? (shm-fxhash-count fxh) 3)
      (check-equal? (shm-fxhash-ref fxh 2) -22)
      (shm-fxhash-set! fxh 2 -222) ; overwrite
      (check-equal? (shm-fxhash-count fxh) 3)
      (check-equal? (shm-fxhash-ref fxh 2) -222)
      (shm-fxhash-set! fxh 4 -4)
      (check set=? (shm-fxhash->list fxh) '((1 . -1) (2 . -222) (3 . -3) (4 . -4)))
      (close-shm-fxhash fxh))

    (test-case "dict-ref fallback and missing-key error"
      (define fxh (make-shm-fxhash))
      (check-exn exn:fail:contract? (λ () (dict-ref fxh 999)))
      (check-equal? (dict-ref fxh 999 #f) #f)
      (check-equal? (dict-ref fxh 999 (λ () 'fallback-value)) 'fallback-value)
      (check-exn exn:fail:contract? (λ () (shm-fxhash-ref fxh -1)))
      (check-exn exn:fail:contract? (λ () (shm-fxhash-remove! fxh -1)))
      (close-shm-fxhash fxh)
      (check-exn exn:fail:contract? (λ () (make-shm-fxhash '((-1 . 10)))))
      (check-exn exn:fail? (λ () (make-shm-fxhash '((5 . 10) (5 . 20))))))

    (test-case "make-shm-fxhash with fixed seed and incremental set!"
      (define keys '(0 1 2 3 4))
      (define vals '(1974 1973 1977 1975 1972))
      (define fxh1 (make-shm-fxhash (map cons keys vals) #:seed 2143012864))
      (check set=? (shm-fxhash-keys fxh1) keys)
      (check set=? (shm-fxhash-values fxh1) vals)
      (close-shm-fxhash fxh1)

      (define fxh2 (make-shm-fxhash '()))
      (shm-fxhash-set! fxh2 2 -2)
      (check-equal? (shm-fxhash-ref fxh2 2) -2)
      (shm-fxhash-set! fxh2 3 -3)
      (check-equal? (shm-fxhash-ref fxh2 3) -3)
      (shm-fxhash-set! fxh2 4 -4)
      (check-equal? (shm-fxhash-ref fxh2 4) -4)
      (check set=? (shm-fxhash-keys fxh2) '(2 3 4))
      (close-shm-fxhash fxh2))))
