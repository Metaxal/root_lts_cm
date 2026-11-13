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

(require racket/private/kw
         (for-syntax racket/base syntax/parse))

(provide assert)

(define (raise-assert-error syms vals ctx-syms ctx-vals active-var-syms stx-where)
  (define filtered-ctx
    (for/list ([sym (in-list ctx-syms)]
               [val (in-list ctx-vals)]
               #:when (not (member sym active-var-syms)))
      (cons sym val)))
  (define msg-suffix
    (string-append
     (if (null? syms)
         ""
         (apply string-append
                "\n arguments:"
                (map (λ (sym val) (format "\n  ~a: ~v" sym val)) syms vals)))
     (if (null? filtered-ctx)
         ""
         (apply string-append
                "\n context:"
                (map (λ (pair) (format "\n  ~a: ~v" (car pair) (cdr pair)))
                     filtered-ctx)))
     (if (and (null? syms) (null? filtered-ctx))
         "" ; no terminating "\n" in case single line, to be followed by " in ..."
         "\n"))) ; multiline
  (raise-syntax-error #f "Assertion failed" stx-where #f '() msg-suffix))

(begin-for-syntax
  (define-splicing-syntax-class assert-arg
    #:attributes (sym val call-expr var-sym bind-entry)
    (pattern (~seq kw:keyword v:id)
             #:do [(define tmp-id (car (generate-temporaries #'(v))))]
             #:attr sym (format "~a ~a" (syntax-e #'kw) (syntax-e #'v))
             #:attr val tmp-id
             #:attr call-expr (list #'kw tmp-id)
             #:attr var-sym (syntax-e #'v)
             #:attr bind-entry (list tmp-id #'v))
    (pattern (~seq kw:keyword e:expr)
             #:do [(define tmp-id (car (generate-temporaries #'(e))))]
             #:attr sym (format "~a" (syntax-e #'kw))
             #:attr val tmp-id
             #:attr call-expr (list #'kw tmp-id)
             #:attr var-sym #f
             #:attr bind-entry (list tmp-id #'e))
    (pattern v:id
             #:do [(define tmp-id (car (generate-temporaries #'(v))))]
             #:attr sym (symbol->string (syntax-e #'v))
             #:attr val tmp-id
             #:attr call-expr (list tmp-id)
             #:attr var-sym (syntax-e #'v)
             #:attr bind-entry (list tmp-id #'v))
    (pattern e:expr
             #:do [(define tmp-id (car (generate-temporaries #'(e))))]
             #:attr sym #f
             #:attr val #'#f
             #:attr call-expr (list tmp-id)
             #:attr var-sym #f
             #:attr bind-entry (list tmp-id #'e))))

(begin-for-syntax
  (define-splicing-syntax-class assert-ctx
    #:attributes (name val)
    (pattern v:id
      #:attr name #'v
      #:attr val #'v)
    (pattern (~seq #:with v:id e:expr)
      #:attr name #'v
      #:attr val #'e)
    (pattern e:expr
      #:attr name #'e
      #:attr val #'e)))

(define-syntax (assert stx)
  (syntax-parse stx
    [(_ (op:id a:assert-arg ...) ctx:assert-ctx ...)
     #:when (let ([val (syntax-local-value #'op (λ () #f))])
              (or (not val) (kw-expander? val)))
     (define syms (attribute a.sym))
     (define vals (attribute a.val))
     (define active-pairs
       (for/list ([sym (in-list syms)]
                  [val-stx (in-list vals)]
                  #:when (and sym (not (and (syntax? val-stx) (eq? (syntax-e val-stx) #f)))))
         (cons sym val-stx)))
     (define args-list (apply append (attribute a.call-expr)))
     (define var-syms (filter (λ (x) x) (attribute a.var-sym)))
     (define bind-entries (attribute a.bind-entry))
     (with-syntax ([test (syntax-case stx () [(_ test _ctx ...) #'test])]
                   [((tmp-var val-expr) ...) bind-entries]
                   [(sym-str ...) (map car active-pairs)]
                   [(val-tmp ...) (map cdr active-pairs)]
                   [(flat-arg ...) args-list]
                   [(active-var-sym ...) (map (λ (s) (datum->syntax #'op s)) var-syms)])
       #'(let ([tmp-var val-expr] ...)
           (unless (op flat-arg ...)
             (raise-assert-error
              '(sym-str ...) (list val-tmp ...) '(ctx.name ...) (list ctx.val ...) '(active-var-sym ...) #'test))))]
    [(_ test:expr ctx:assert-ctx ...)
     #'(unless test
         (raise-assert-error '() '() '(ctx.name ...) (list ctx.val ...) '() #'test))]))

