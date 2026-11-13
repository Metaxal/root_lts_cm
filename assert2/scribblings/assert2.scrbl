#lang scribble/manual
@;{ Copyright 2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License. }

@(require (for-label racket/base
                     "../main.rkt"))

@title{Assert2}
@author{Laurent Orseau}

@defmodule[assert2]

Simple assertions with automatic printing of argument values and additional context on failure.

When the test expression is a procedure application like @racket[(assert (= x y))], the values
of the arguments are automatically included in the error message.
Additional context variables can be appended after the test expression.

@section{Usage}

@defform[(assert test-expr ctx ...)
         #:grammar ([ctx id
                         (code:line #:with id expr)
                         expr])]{

 Evaluates @racket[test-expr]. If it returns a true value, does nothing.
 If it returns @racket[#f], raises an @racket[exn:fail:syntax] error with:

 @itemlist[
 @item{The source location of the @racket[assert] form.}
 @item{If @racket[test-expr] is a procedure application,
       the values of arguments are printed under @tt{arguments:}:
       @itemlist[
       @item{For a positional identifier argument @racket[id], its value is printed as @tt{id: value}.}
       @item{For a keyword identifier argument @racket[#:kw id], its value is printed as @tt{#:kw id: value}.}
       @item{For a keyword expression argument @racket[#:kw expr] (where @racket[expr] is not an identifier),
             its value is printed as @tt{#:kw: value}.}
       @item{Positional expression arguments (not identifiers) are not printed.}
       ]}
 @item{Any additional @racket[ctx] values are printed under @tt{context:}.
       A bare @racket[id] prints its name and value.
       @racket[#:with id expr] prints @racket[id] with the value of @racket[expr].
       A bare @racket[expr] prints both the expression text and its value.}
 ]
}

@section{Examples}

Basic assertion — prints argument values on failure:
@codeblock{
 (define x 2)
 (define y 3)
 (assert (= x y))
 ;; =: Assertion failed
 ;;  arguments:
 ;;   x: 2
 ;;   y: 3
 ;;  in: (= x y)
}

With additional context:
@codeblock{
 (assert (= x y) z #:with total (+ x y z))
 ;; =: Assertion failed
 ;;  arguments:
 ;;   x: 2
 ;;   y: 3
 ;;  context:
 ;;   z: 4
 ;;   total: 9
 }

With keyword arguments:
@codeblock{
 (define (check-val x #:min-val min-val #:max-val max-val)
   #f)
 (let ([x 12] [m 15])
   (assert (check-val x #:min-val m #:max-val (+ 10 10))))
 ;; check-val: Assertion failed
 ;;  arguments:
 ;;   x: 12
 ;;   #:min-val m: 15
 ;;   #:max-val: 20
 ;;  in: (check-val x #:min-val m #:max-val (+ 10 10))
 }

Suppressing argument printing with @racket[or]:
@codeblock{
 ;; Hide all arguments:
 (assert (or (= x y)))
 ;; or: Assertion failed

 ;; Hide only y:
 (assert (= x (or y)))
 ;; =: Assertion failed
 ;;  arguments:
 ;;   x: 2
}

@section{Design Notes}

The macro distinguishes procedure applications from syntax forms (like @racket[and], @racket[or])
using @racket[syntax-local-value]. When the operator is a procedure, identifier arguments are
captured and printed. When it is a syntax form, the test is evaluated as-is without argument
introspection (since the arguments may not all be evaluated due to short-circuiting).
