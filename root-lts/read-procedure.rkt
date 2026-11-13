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

;; This can read things like #<procedure:string-append>, while the default reader
;; raises an exception.
(define readtable-#<procedure:>
  (make-readtable
   (current-readtable)
   #\<
   'dispatch-macro
   (case-lambda
     [(ch port) ; read-mode only (no read-syntax)
      (define sym (read port))
      (case sym
        [(eof>) eof]
        [else
         (define str (symbol->string sym))
         (vector (string->symbol (substring str 0 (- (string-length str) 1))))])]
     [(ch port src line col pos)
      (error "not implemented")])))

(module+ test
  (require rackunit
           racket/port)
  (check-equal?
   (parameterize ([current-readtable readtable-#<procedure:>])
     (with-input-from-string "(i guess #(is this #<procedure:argh> true?) it is)" read))
   '(i guess #(is this #(procedure:argh) true?) it is)))

