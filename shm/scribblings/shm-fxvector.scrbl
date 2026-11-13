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

@require[
  "../shm-fxvector.rkt"
  (for-label racket/base
             racket/fixnum
             ffi/unsafe
             "../shared-memory.rkt"
             "../shm-fxvector.rkt")
  scribble/example
]
@(define make-my-eval
   (λ () (make-base-eval '(require racket/fixnum shm/shm-fxvector))))

@title{Shared Memory Fixnum Vectors}
@author{Laurent Orseau}

@defmodule[shm/shm-fxvector]

This module provides a specialized vector for storing fixnums in shared memory, analogous to Racket's @racket[fxvector]. It is built on top of the @racketmodname[shm/shared-memory] primitives and offers a high-performance, `memcpy`-based interface for bulk operations.

@section{Fixnum Representation}

@bold{Notice}: The fixnums stored in a @racket[shm-fxvector] are C integers of type @racket[_int64], not tagged Racket fixnums. This allows for direct memory mapping and fast operations but means they have a slightly different range than standard Racket fixnums. This also means there is no direct, zero-copy way to treat a Racket @racket[fxvector] as a @racket[shm-fxvector] (unlike with @racket[flvector]s).

@section{Constructors and Predicates}

@defproc[(make-shm-fxvector [len exact-nonnegative-integer?]
                            [initial-val fixnum? 0]
                            [#:unlink-on-exit? unlink? boolean? #true])
         shm-fxvector?]{
  Creates a new shared-memory fixnum vector of length @racket[len].

  Each element is initialized to @racket[initial-val]. If @racket[initial-val] is not 0, this uses the efficient @racket[memfill] operation.

  If @racket[unlink?] is true (the default), the underlying shared memory segment is automatically unlinked when the Racket process exits.
}

@defproc[(shm-fxvector [#:unlink-on-exit? unlink? boolean? #true]
                       [v fixnum?] ...)
         shm-fxvector?]{
  Creates a new shared-memory fixnum vector containing the given fixnum values @racket[v] ....

  The @racket[#:unlink-on-exit?] flag behaves the same as in @racket[make-shm-fxvector].
  @examples[
    #:eval (make-my-eval)
    (define sfxv (shm-fxvector 10 20 30))
    (shm-fxvector-ref sfxv 1)
    (close-shm-fxvector sfxv)
  ]
}

@defproc[(shm-fxvector? [v any/c]) boolean?]{
  Returns @racket[#true] if @racket[v] is a shared memory fixnum vector, @racket[#false] otherwise.
}

@section[#:tag-prefix "shm-fxvector"]{Sharing and Closing}

@defproc[(get-shm-fxvector [name bytes?]
                           [#:read-only? read-only? boolean? #false]
                           [#:unlink-on-exit? unlink? boolean? #false])
         shm-fxvector?]{
  Attaches to an existing shared-memory fixnum vector identified by @racket[name]. The name should be obtained from the creating process via @racket[shm-fxvector-name].
}

@defproc[(close-shm-fxvector [sfxv shm-fxvector?]) void?]{
  Closes the shared-memory fixnum vector, releasing the underlying shared memory segment.
  After calling this, the @racket[sfxv] object becomes invalid.
}

@defproc[(shm-fxvector-name [sfxv shm-fxvector?]) (or/c bytes? #f)]{
  Returns the POSIX name of the shared memory object, which can be used by other processes to attach to it via @racket[get-shm-fxvector]. Returns @racket[#f] if the vector has been unlinked.
}

@defproc[(shm-fxvector-ptr [sfxv shm-fxvector?]) (or/c cpointer? #f)]{
  Returns a C pointer to the start of the memory region for the vector. Returns @racket[#f] if the vector has been unmapped.
}

@section[#:tag-prefix "shm-fxvector"]{Vector Operations}

@defproc[(shm-fxvector-length [sfxv shm-fxvector?]) exact-nonnegative-integer?]{
  Returns the number of elements in the vector.
}

@defproc[(shm-fxvector-ref [sfxv shm-fxvector?] [i exact-nonnegative-integer?]) fixnum?]{
  Returns the value of the vector @racket[sfxv] at index @racket[i].
}

@defproc[(shm-fxvector-set! [sfxv shm-fxvector?] [i exact-nonnegative-integer?] [v fixnum?]) void?]{
  Sets the value of the vector @racket[sfxv] at index @racket[i] to @racket[v].
}

@defproc[(shm-fxvector-zero! [sfxv shm-fxvector?]) void?]{
  Fills the entire vector with zeros using the efficient @racket[memset] operation.
}

@defproc[(shm-fxvector-fill! [sfxv shm-fxvector?] [v fixnum?]) void?]{
  Fills the entire vector with the value @racket[v] using an efficient memory-copying implementation.
}

@defproc[(shm-fxvector-copy! [dest shm-fxvector?]
                             [dest-start exact-nonnegative-integer?]
                             [src shm-fxvector?]
                             [src-start exact-nonnegative-integer? 0]
                             [src-end exact-nonnegative-integer? (shm-fxvector-length src)])
         void?]{
  Copies elements from the source vector @racket[src] to the destination vector @racket[dest].
  This operation is highly efficient as it uses @racket[memcpy].
}

@section[#:tag-prefix "shm-fxvector"]{Conversions}

@defproc[(shm-fxvector->fxvector [sfxv shm-fxvector?]) fxvector?]{
  Creates a new Racket @racket[fxvector] containing a copy of the elements from the shared-memory vector @racket[sfxv].
}

@defproc[(fxvector->shm-fxvector [fxv fxvector?] [#:unlink-on-exit? unlink? boolean? #true]) shm-fxvector?]{
  Creates a new shared-memory fixnum vector containing a copy of the elements from the Racket @racket[fxv].
}

@section[#:tag-prefix "shm-fxvector"]{Iteration}

@defproc[(in-shm-fxvector [sfxv shm-fxvector?]
                          [start exact-nonnegative-integer? 0]
                          [stop (or/c exact-nonnegative-integer? #f) #f]
                          [step exact-nonnegative-integer? 1])
         sequence?]{
  Returns a @tech[#:doc '(lib "scribblings/reference/reference.scrbl") #:key "sequences"]{sequence} for iterating through the elements of a shared-memory fixnum vector.
}

@section[#:tag-prefix "shm-fxvector"]{Unsafe Operations}

These operations omit bounds checking and are inlined for performance. Use them only in performance-critical code where bounds are guaranteed to be valid.

@defproc[(unsafe-shm-fxvector-length [sfxv shm-fxvector?]) exact-nonnegative-integer?]{
  The unsafe version of @racket[shm-fxvector-length].
}

@defproc[(unsafe-shm-fxvector-ref [sfxv shm-fxvector?] [i exact-nonnegative-integer?]) fixnum?]{
  The unsafe version of @racket[shm-fxvector-ref].
}

@defproc[(unsafe-shm-fxvector-set! [sfxv shm-fxvector?] [i exact-nonnegative-integer?] [v fixnum?]) void?]{
  The unsafe version of @racket[shm-fxvector-set!].
}
