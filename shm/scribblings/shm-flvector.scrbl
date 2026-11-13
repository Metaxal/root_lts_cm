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
  "../shm-flvector.rkt"
  (for-label racket/base
             racket/flonum
             ffi/unsafe
             "../shared-memory.rkt"
             "../shm-flvector.rkt")
  scribble/example
]
@(define make-my-eval
   (λ () (make-base-eval '(require shm/shm-flvector racket/flonum))))

@title{Shared Memory Flonum Vectors}
@author{Laurent Orseau}

@defmodule[shm/shm-flvector]

This module provides a specialized vector for storing flonums in shared memory, analogous to Racket's @racket[flvector]. It is built on top of the @racketmodname[shm/shared-memory] primitives and offers a high-performance, `memcpy`-based interface for bulk operations.

A key feature of this module is the ability to treat a regular Racket @racket[flvector] as a shared-memory vector without copying data, via @racket[flvector-as-shm-flvector].

@section[#:tag-prefix "shm-flvector"]{Constructors and Predicates}

@defproc[(make-shm-flvector [len exact-nonnegative-integer?]
                            [#:unlink-on-exit? unlink? boolean? #true])
         shm-flvector?]{
  Creates a new shared-memory flonum vector of length @racket[len]. The vector is initialized to all zeros.

  If @racket[unlink?] is true (the default), the underlying shared memory segment is automatically unlinked when the Racket process exits.
}

@defproc[(shm-flvector [#:unlink-on-exit? unlink? boolean? #true]
                       [v flonum?] ...)
         shm-flvector?]{
  Creates a new shared-memory flonum vector containing the given flonum values @racket[v] ....

  The @racket[#:unlink-on-exit?] flag behaves the same as in @racket[make-shm-flvector].
  @examples[
    #:eval (make-my-eval)
    (define sflv (shm-flvector 1.0 2.0 3.0))
    (shm-flvector-ref sflv 1)
    (close-shm-flvector sflv)
  ]
}

@defproc[(shm-flvector? [v any/c]) boolean?]{
  Returns @racket[#true] if @racket[v] is a shared memory flonum vector, @racket[#false] otherwise.
}

@section[#:tag-prefix "shm-flvector"]{Sharing and Closing flvectors}

@defproc[(get-shm-flvector [name bytes?]
                           [#:read-only? read-only? boolean? #false]
                           [#:unlink-on-exit? unlink? boolean? #false])
         shm-flvector?]{
  Attaches to an existing shared-memory flonum vector identified by @racket[name]. The name should be obtained from the creating process via @racket[shm-flvector-name].
}

@defproc[(close-shm-flvector [sflv shm-flvector?]) void?]{
  Closes the shared-memory flonum vector, releasing the underlying shared memory segment.
  This function is safe to call on a vector created with @racket[flvector-as-shm-flvector] (it does nothing).
  After calling this, the @racket[sflv] object becomes invalid.
}

@defproc[(shm-flvector-name [sflv shm-flvector?]) (or/c bytes? #f)]{
  Returns the POSIX name of the shared memory object, which can be used by other processes to attach to it via @racket[get-shm-flvector]. Returns @racket[#f] if the vector has been unlinked or was created from a Racket @racket[flvector].
}

@defproc[(shm-flvector-ptr [sflv shm-flvector?]) (or/c cpointer? #f)]{
  Returns a C pointer to the start of the memory region for the vector. Returns @racket[#f] if the vector has been unmapped.
}

@section[#:tag-prefix "shm-flvector"]{Vector Operations}

@defproc[(shm-flvector-length [sflv shm-flvector?]) exact-nonnegative-integer?]{
  Returns the number of elements in the vector.
}

@defproc[(shm-flvector-ref [sflv shm-flvector?] [i exact-nonnegative-integer?]) flonum?]{
  Returns the value of the vector @racket[sflv] at index @racket[i].
}

@defproc[(shm-flvector-set! [sflv shm-flvector?] [i exact-nonnegative-integer?] [v flonum?]) void?]{
  Sets the value of the vector @racket[sflv] at index @racket[i] to @racket[v].
}

@defproc[(shm-flvector-zero! [sflv shm-flvector?]) void?]{
  Fills the entire vector with zeros using the efficient @racket[memset] operation.
}

@defproc[(shm-flvector-copy! [dest shm-flvector?]
                             [dest-start exact-nonnegative-integer?]
                             [src shm-flvector?]
                             [src-start exact-nonnegative-integer? 0]
                             [src-end exact-nonnegative-integer? (shm-flvector-length src)])
         void?]{
  Copies elements from the source vector @racket[src] to the destination vector @racket[dest].
  This operation is highly efficient as it uses @racket[memcpy].
}

@section[#:tag-prefix "shm-flvector"]{Conversions and Zero-Copy Views}

@defproc[(shm-flvector->flvector [sflv shm-flvector?]) flvector?]{
  Creates a new Racket @racket[flvector] containing a copy of the elements from the shared-memory vector @racket[sflv].
}

@defproc[(flvector->shm-flvector [flv flvector?]) shm-flvector?]{
  Creates a new shared-memory flonum vector containing a copy of the elements from the Racket @racket[flv].
}

@defproc[(flvector-as-shm-flvector [flv flvector?]) shm-flvector?]{
  Returns a @racket[shm-flvector?] that shares the same underlying memory as the given Racket @racket[flvector].

  @bold{This is a zero-copy operation.} Modifications to the returned vector will be reflected in the original @racket[flvector], and vice-versa.

  The returned vector cannot be shared across processes, as its memory was not allocated in a shared segment. It is primarily useful for providing a uniform interface to both shared and non-shared flonum vectors.

  @bold{Important}: The returned object holds a reference to the original @racket[flv] to prevent it from being garbage-collected, which would invalidate the memory pointer.

  @examples[
    #:eval (make-my-eval)
    (define vec (flvector 1.0 2.0 3.0))
    (define sham (flvector-as-shm-flvector vec))
    (shm-flvector-set! sham 1 99.0)
    (flvector-ref vec 1)
  ]
}

@section[#:tag-prefix "shm-flvector"]{Iteration}

@defproc[(in-shm-flvector [sflv shm-flvector?]
                          [start exact-nonnegative-integer? 0]
                          [stop (or/c exact-nonnegative-integer? #f) #f]
                          [step exact-nonnegative-integer? 1])
         sequence?]{
  Returns a @tech[#:doc '(lib "scribblings/reference/reference.scrbl") #:key "sequences"]{sequence} for iterating through the elements of a shared-memory flonum vector.
}

@defform[(for/shm-flvector ([id sflv-expr] ...) body ...+)]{
  Like @racket[for/vector], but for shared-memory flonum vectors.
}

@defform[(for*/shm-flvector ([id sflv-expr] ...) body ...+)]{
  Like @racket[for*/vector], but for shared-memory flonum vectors.
}

@section[#:tag-prefix "shm-flvector"]{Unsafe Operations}

These operations omit bounds checking and are inlined for performance. Use them only in performance-critical code where bounds are guaranteed to be valid.

@defproc[(unsafe-shm-flvector-length [sflv shm-flvector?]) exact-nonnegative-integer?]{
  The unsafe version of @racket[shm-flvector-length].
}

@defproc[(unsafe-shm-flvector-ref [sflv shm-flvector?] [i exact-nonnegative-integer?]) flonum?]{
  The unsafe version of @racket[shm-flvector-ref].
}

@defproc[(unsafe-shm-flvector-set! [sflv shm-flvector?] [i exact-nonnegative-integer?] [v flonum?]) void?]{
  The unsafe version of @racket[shm-flvector-set!].
}
