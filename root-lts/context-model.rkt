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

(require (only-in "root-lts.rkt" make-mock-node)
         racket/dict
         text-table
         define2)

(provide (all-defined-out))

;;; Contexts are encoded as Racket fixnum (60 bits) so as to use a fast hash from arbitrary
;;; fixnum to a row in the CDB matrices — see  "cdb.rkt".
;;;
;;; See also  "from-lts-cm/byte-board.rkt" and "from-lts-cm/encode.rkt".
;;;
;;; See tests in tests/context-model.rkt

;; Returns the number of mutex sets gathered by `collect-contexts` for the given domain state.
(define (get-n-mutex-sets #:! collect-contexts #:! domain-state)
  (define n 0)
  (collect-contexts domain-state (make-mock-node #:state domain-state) (λ (enc) (set! n (+ n 1))))
  n)

(define (print-n-mutex-sets-table #:! collect-contexts-dict #:! domain-state)
  (define table
    (for/list ([(id proc) (in-dict collect-contexts-dict)])
      (list id (get-n-mutex-sets #:domain-state domain-state #:collect-contexts proc))))
  (print-simple-table
   #:align '(left right)
   (cons (list "id" "n-mutex-sets") table)))
