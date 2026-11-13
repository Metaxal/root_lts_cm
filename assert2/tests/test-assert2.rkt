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
         assert2
         (for-syntax racket/base))

;; ============================================
;; Tests for assert2
;; ============================================

;; Helper: extract the error message from a failing assertion
(define-syntax-rule (assert-error-message body)
  (with-handlers ([exn:fail? exn-message])
    body
    (error "expected assertion to fail but it succeeded")))

;; ----------------------------
;; Basic pass/fail
;; ----------------------------

;; Passing assertions should not raise
(assert #t)
(assert (= 2 2))
(assert (< 1 2))
(assert (string? "hello"))
(assert (and #t #t))
(assert (or #f #t))

;; Failing assertion raises exn:fail:syntax
(check-exn exn:fail:syntax? (λ () (assert #f)))
(check-exn exn:fail:syntax? (λ () (assert (= 1 2))))

;; ----------------------------
;; Error message: operator name
;; ----------------------------

;; The operator name appears in the error
(check-regexp-match #rx"=: Assertion failed"
                    (assert-error-message (assert (= 1 2))))
(check-regexp-match #rx"<: Assertion failed"
                    (assert-error-message (assert (< 3 2))))
(check-regexp-match #rx"string\\?: Assertion failed"
                    (assert-error-message (assert (string? 42))))

;; ----------------------------
;; Auto-printing argument values
;; ----------------------------

;; When the operator is a procedure and arguments are identifiers,
;; their values are printed
(let ([x 3] [y 5])
  (define msg (assert-error-message (assert (= x y))))
  (check-regexp-match #rx"x: 3" msg)
  (check-regexp-match #rx"y: 5" msg))

;; Non-identifier arguments (expressions) are not printed
(let ([x 3])
  (define msg (assert-error-message (assert (= x (+ 1 1)))))
  (check-regexp-match #rx"x: 3" msg)
  ;; (+ 1 1) is an expression, not an identifier — not printed as an argument
  (check-false (regexp-match? #rx"arguments:.*\\(\\+ 1 1\\)" msg)))

;; ----------------------------
;; Context values
;; ----------------------------

;; Extra identifiers after the test are printed as context
(let ([x 2] [y 3] [z 99])
  (define msg (assert-error-message (assert (= x y) z)))
  (check-regexp-match #rx"context:" msg)
  (check-regexp-match #rx"z: 99" msg))

;; #:with binds a name to an expression in context
(let ([x 2] [y 3])
  (define msg (assert-error-message (assert (= x y) #:with sum (+ x y))))
  (check-regexp-match #rx"sum: 5" msg))

;; Multiple context values
(let ([x 2] [y 3] [z 4])
  (define msg (assert-error-message (assert (= x y) z #:with total (+ x y z))))
  (check-regexp-match #rx"z: 4" msg)
  (check-regexp-match #rx"total: 9" msg))

;; Context values that are also arguments are not duplicated
(let ([x 2] [y 3])
  (define msg (assert-error-message (assert (= x y) x)))
  (check-regexp-match #rx"arguments:" msg)
  (check-regexp-match #rx"x: 2" msg)
  ;; x should appear only once (as argument), not again in context
  (check-false (regexp-match? #rx"context:.*x:" msg)))

;; ----------------------------
;; Syntax forms (or, and)
;; ----------------------------

;; When the operator is a syntax form, args are NOT introspected
;; (because short-circuit evaluation means not all args may be evaluated)
(let ([x #f])
  (define msg (assert-error-message (assert (and x (error "shouldn't reach")))))
  (check-regexp-match #rx"and: Assertion failed" msg)
  ;; No arguments section since `and` is syntax
  (check-false (regexp-match? #rx"arguments:" msg)))

;; Wrapping with `or` suppresses argument printing
(let ([x 2] [y 3])
  (define msg (assert-error-message (assert (or (= x y)))))
  (check-regexp-match #rx"or: Assertion failed" msg)
  (check-false (regexp-match? #rx"arguments:" msg)))

;; Partial suppression: only some args hidden
(let ([x 2] [y 3])
  (define msg (assert-error-message (assert (= x (or y)))))
  (check-regexp-match #rx"=: Assertion failed" msg)
  (check-regexp-match #rx"x: 2" msg)
  ;; y is wrapped in (or ...), so it's an expression, not an identifier
  (check-false (regexp-match? #rx"y: 3" msg)))

;; ----------------------------
;; Keywords in assertions
;; ----------------------------

(let ([f (λ (a #:b b) b)])
  (check-exn exn:fail:syntax? (λ () (assert (f #t #:b #f)))))

(let ()
  (define (my-test-check a #:foo b #:bar c) #f)
  (let ([x 3] [y 4] [z 5])
    (define msg (assert-error-message (assert (my-test-check x #:foo y #:bar (+ z 10)))))
    (check-regexp-match #rx"arguments:" msg)
    (check-regexp-match #rx"x: 3" msg)
    (check-regexp-match #rx"#:foo y: 4" msg)
    (check-regexp-match #rx"#:bar: 15" msg)))

;; ----------------------------
;; Single evaluation of arguments
;; ----------------------------

(let ()
  (define eval-count 0)
  (define (get-arg)
    (set! eval-count (+ eval-count 1))
    10)
  (define (my-test a #:b b) #f)
  (check-exn exn:fail:syntax?
             (λ ()
               (assert (my-test (get-arg) #:b (get-arg)))))
  (check-equal? eval-count 2))

;; ----------------------------
;; Context with #:with is lazy
;; ----------------------------

;; #:with expressions are only evaluated if the assertion fails
(assert (= 2 2) #:with a (error "don't evaluate me!"))

;; ----------------------------
;; Multiple operators
;; ----------------------------

(check-exn exn:fail:syntax?
           (λ () (assert (>= 1 5))))
(check-exn exn:fail:syntax?
           (λ () (assert (equal? "a" "b"))))
(check-exn exn:fail:syntax?
           (λ () (assert (even? 3))))

;; Passing multi-argument assertions
(assert (< 1 2 3))
(assert (<= 1 1 2))
(assert (= 5 5))
(assert (equal? '(1 2) '(1 2)))

;; ----------------------------
;; Expression as context (no name)
;; ----------------------------

(let ([x 2])
  (define msg (assert-error-message (assert (= x 5) (+ x 10))))
  ;; The expression and its value should appear
  (check-regexp-match #rx"12" msg))

;; ----------------------------
;; Exact assertion message format checks
;; ----------------------------

(define-syntax (check-error-messages stx)
  (syntax-case stx ()
    [(_ [test pre maybe post] ...)
     #'(begin
         (check-regexp-match
          (pregexp (string-append (regexp-quote pre)
                                  "(\n  in: " (regexp-quote maybe) ")?"
                                  (regexp-quote post)
                                  "$"))
          (with-handlers ([exn:fail? (λ (e) (exn-message e))]) test))
         ...)]))

(define (my-check a #:foo b #:bar c)
  #f)

(check-error-messages
 [(assert (= 2 3))
  "=: Assertion failed" "(= 2 3)" ""]
 [(let ([x 3]) (assert (= 2 x)))
  "=: Assertion failed" "(= 2 x)" "\n arguments:\n  x: 3\n"]
 [(let ([x 3]) (assert (= 2 x) x))
  "=: Assertion failed" "(= 2 x)" "\n arguments:\n  x: 3\n"] ; no context because x is already in arguments
 [(let ([x 3]) (assert (= 2 3) x))
  "=: Assertion failed" "(= 2 3)" "\n context:\n  x: 3\n"]
 [(let ([x #t]) (assert (and #f (error "shouldn't be raised"))))
  "and: Assertion failed" "(and #f (error \"shouldn't be raised\"))" ""]
 [(let ([x 2] [y 3] [z 4]) (assert (= x y) z #:with l (+ 2 3 4)))
  "=: Assertion failed" "(= x y)" "\n arguments:\n  x: 2\n  y: 3\n context:\n  z: 4\n  l: 9\n"]
 [(let ([x 2] [y 3]) (assert (= x (or y))))
  "=: Assertion failed" "(= x (or y))" "\n arguments:\n  x: 2\n"]
 [(let ([x 2] [y 3]) (assert (or (= x y))))
  "or: Assertion failed" "(or (= x y))" ""]
 ;; Check keywords are fine
 [(let ([f (λ (a #:b b) b)]) (assert (f #t #:b #f)))
  "f: Assertion failed" "(f #t #:b #f)" "\n arguments:\n  #:b: #f\n"]
 ;; Check keyword checking with variables and context
 [(let ([x 3] [y 4] [z 5]) (assert (my-check x #:foo y #:bar (+ z 10)) x y z #:with sum (+ x y)))
  "my-check: Assertion failed" "(my-check x #:foo y #:bar (+ z 10))"
  "\n arguments:\n  x: 3\n  #:foo y: 4\n  #:bar: 15\n context:\n  z: 5\n  sum: 7\n"])

