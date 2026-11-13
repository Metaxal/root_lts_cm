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

(require define2)

(provide make-cache-ref!)

;===============;
;=== Caching ===;
;===============;

;; Caching mechanism with conditional updates based on a key.
;; The key `#f` has a special meaning.
(define (make-cache-ref! init-value [key #f] #:? [key= equal?])
  (define current-key key)
  (define current-value init-value)
  (λ ([updater #f] #:? [key #f])
    (cond [(and updater key)
           ;; If both key and updater are provided, update only when key differs from current-key.
           (unless (key= key current-key)
             (set! current-value (updater current-value))
             (set! current-key key))]
          [key
           ;; If only key is non-#f, update current-key unconditionally.
           (set! current-key key)]
          [updater
           ;; If only updater is non-#f, update current-value unconditionally.
           (set! current-value (updater current-value))]
          [else (void)])
    ;; Always returns the stored value
    current-value))

(module+ test
  (require rackunit)
  (let ()
    (define aref! (make-cache-ref! 'init))
    (check-equal? (aref!) 'init)
    (check-equal? (aref! (λ (old) 'aaa) #:key 0)
                  'aaa)
    (check-equal? (aref!) 'aaa) ; should not change
    (check-equal? (aref! (λ (old) (error "doesn't happen")) #:key 0) 'aaa) ; should not change
    (check-equal? (aref! (λ (old) 'bbb) #:key 1) 'bbb))) ; update because different key


