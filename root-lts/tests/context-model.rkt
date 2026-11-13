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
         (only-in "../from-lts-cm/misc.rkt" silent)
         "../context-model.rkt")

(test-case "get-n-mutex-sets"
  (define (mock-collect-contexts-3 _domain-state _nd collect!)
    (collect! 1)
    (collect! 2)
    (collect! 3))

  (define (mock-collect-contexts-0 _domain-state _nd _collect!)
    (void))

  (check-equal? (get-n-mutex-sets #:collect-contexts mock-collect-contexts-3 #:domain-state 'dummy-state) 3)
  (check-equal? (get-n-mutex-sets #:collect-contexts mock-collect-contexts-0 #:domain-state 'dummy-state) 0))

(test-case "print-n-mutex-sets-table"
  (define (mock-collect-contexts-5 _domain-state _nd collect!)
    (for ([i (in-range 5)]) (collect! i)))

  (define (mock-collect-contexts-2 _domain-state _nd collect!)
    (for ([i (in-range 2)]) (collect! i)))

  (define mock-collect-contexts-dict
    (list (cons 'foo mock-collect-contexts-5)
          (cons 'bar mock-collect-contexts-2)))

  (check-true (void? (silent (print-n-mutex-sets-table #:collect-contexts-dict mock-collect-contexts-dict
                                                       #:domain-state 'dummy-state)))))
