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

(provide readtable-#<procedure:>)

(define (read-unreadable-form port)
  (define out (open-output-string))
  (let loop ([depth 1])
    (define ch (read-char port))
    (cond
      [(eof-object? ch)
       (error 'readtable-#<procedure:>
              "Unexpected EOF inside #<...> unreadable value after: ~v"
              (get-output-string out))]
      [(char=? ch #\>)
       (if (= depth 1)
           (vector (string->symbol (get-output-string out)))
           (begin
             (write-char ch out)
             (loop (- depth 1))))]
      [(and (char=? ch #\#)
            (let ([next (peek-char port)])
              (and (char? next) (char=? next #\<))))
       (write-char ch out)
       (write-char (read-char port) out)
       (loop (+ depth 1))]
      [else
       (write-char ch out)
       (loop depth)])))

;; Reads unreadable `#<...>` forms (such as `#<procedure:string-append>` or `#<eof>`)
;; into single-element vectors `#(|...|)` without prematurely returning `eof` or failing.
(define readtable-#<procedure:>
  (make-readtable
   (current-readtable)
   #\<
   'dispatch-macro
   (case-lambda
     [(_ch port)
      (read-unreadable-form port)]
     [(_ch port src line col pos)
      (datum->syntax #f (read-unreadable-form port) (list src line col pos #f))])))

(module+ test
  (require rackunit
           racket/port)
  (check-equal?
   (parameterize ([current-readtable readtable-#<procedure:>])
     (with-input-from-string "(i guess #(is this #<procedure:argh> true?) it is)" read))
   '(i guess #(is this #(procedure:argh) true?) it is))
  ;; `#<eof>` must NOT return `eof` (which would truncate `port->list` / `file->list`),
  ;; and multi-token `#<struct:foo 1>` must be consumed completely up to `>`:
  (check-equal?
   (parameterize ([current-readtable readtable-#<procedure:>])
     (with-input-from-string "((a . #<eof>))\n((b . #<struct:foo 1 2>))\n" port->list))
   '(((a . #(eof))) ((b . #(|struct:foo 1 2|)))))
  (check-exn
   exn:fail?
   (λ ()
     (parameterize ([current-readtable readtable-#<procedure:>])
       (with-input-from-string "(#<unterminated" read)))))

