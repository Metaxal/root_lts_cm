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
 "../shm-fxhash.rkt"
  (for-label racket/base
             racket/dict
             racket/fixnum
             "../shm-fxvector.rkt"
             "../shared-memory.rkt"
             "../shm-fxhash.rkt")
  scribble/example
]
@(define (make-my-eval) (make-base-eval '(require shm/shm-fxhash)))

@title{Shared Memory Fixnum Hash Tables}
@author{Laurent Orseau}

@defmodule[shm/shm-fxhash]

This module provides an implementation of a hash table that resides in POSIX shared memory. It is optimized for storing fixnum keys and fixnum values, making it suitable for inter-process communication where high-performance integer-based lookups and modifications are required.

The hash table uses @hyperlink["https://en.wikipedia.org/wiki/Linear_probing"]{linear probing} for collision resolution and @hyperlink["https://en.wikipedia.org/wiki/Universal_hashing#Avoiding_modular_arithmetic"]{multiplicative hashing} for key distribution.

@section{Important Concurrency Notice}

@bold{This implementation is NOT safe for concurrent access from multiple threads or processes without external locking.} If one process modifies the hash table (e.g., with @racket[shm-fxhash-set!] or @racket[shm-fxhash-remove!]) while another is reading or writing, the internal state can become corrupted. The user of this library is responsible for implementing a proper synchronization mechanism (like a mutex or semaphore) if concurrent access is required.

@section{Core Hash Table Operations}

@defproc[(make-shm-fxhash [initial-data (or/c (listof (cons/c fixnum? fixnum?)) dict? #f) '()]
                          [#:seed seed fixnum? (hashint-random-seed)]
                          [#:more-bits more-bits fixnum? 1])
         shm-fxhash?]{
  Creates a new shared memory hash table.
  @itemize[
    @item{@racket[initial-data]: An optional list of key-value pairs (cons cells) or a Racket dictionary to pre-populate the hash table. Keys and values must be fixnums.}
    @item{@racket[seed]: A fixnum used as the seed for the multiplicative hash function. If not provided, a random seed is generated.}
    @item{@racket[more-bits]: A fixnum indicating the number of additional bits to use for the hash table's internal storage size. This influences the load factor and collision rate. A larger value generally means a larger table and fewer collisions, but more memory usage. The internal storage size is @racket[(expt 2 (+ 1 n-bits))] where @racket[n-bits] is derived from @racket[more-bits] and the number of initial keys.}
  ]
  The table is initialized with all values set to @racket[-1] (indicating an empty slot).
 @examples[
 #:eval (make-my-eval)
 (define h (make-shm-fxhash '((1 . 10) (2 . 20))))
 (shm-fxhash-count h)
 (shm-fxhash-ref h 1)
 (close-shm-fxhash h)
 ]
}

@defproc[(shm-fxhash? [v any/c]) boolean?]{
  Returns @racket[#true] if @racket[v] is a shared memory fixnum hash table, @racket[#false] otherwise.
}

@defproc[(shm-fxhash-count [fxh shm-fxhash?]) fixnum?]{
  Returns the number of key-value pairs currently stored in the hash table.
}

@defproc[(shm-fxhash-set! [fxh shm-fxhash?] [key fixnum?] [value fixnum?]) void?]{
  Associates @racket[key] with @racket[value] in the hash table. If @racket[key] already exists, its value is updated.
  The hash table may be resized (rehashed) if the load factor exceeds a certain threshold (currently 0.5).
 @examples[
 #:eval (make-my-eval)
 (define h (make-shm-fxhash '()))
 (shm-fxhash-set! h 10 100)
 (shm-fxhash-ref h 10)
 (shm-fxhash-set! h 10 101) ; Overwrite
 (shm-fxhash-ref h 10)
 (close-shm-fxhash h)
 ]
}

@defproc[(shm-fxhash-ref [fxh shm-fxhash?] [key fixnum?]) (or/c fixnum? any/c)]{
  Returns the value associated with @racket[key] from the hash table,
 or @racket[#f] if it is not found.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20))))
    (shm-fxhash-ref h 1)
    (or (shm-fxhash-ref h 3) 'not-found)
    (close-shm-fxhash h)
  ]
}

@defproc[(shm-fxhash-remove! [fxh shm-fxhash?] [key fixnum?]) boolean?]{
  Removes the key-value pair associated with @racket[key] from the hash table.
  Returns @racket[#true] if the key was found and removed, @racket[#false] otherwise.
  The underlying storage is not scaled down after removal.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20) (3 . 30))))
    (shm-fxhash-count h)
    (shm-fxhash-remove! h 2)
    (shm-fxhash-count h)
    (shm-fxhash-ref h 2)
    (shm-fxhash-remove! h 5) ; Not found
    (close-shm-fxhash h)
  ]
}

@defproc[(shm-fxhash-keys [fxh shm-fxhash?]) (listof fixnum?)]{
  Returns a list of all keys currently in the hash table. The order is not guaranteed.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20) (3 . 30))))
    (shm-fxhash-keys h)
    (close-shm-fxhash h)
  ]
}

@defproc[(shm-fxhash-values [fxh shm-fxhash?]) (listof fixnum?)]{
  Returns a list of all values currently in the hash table. The order corresponds to the keys returned by @racket[shm-fxhash-keys].
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20) (3 . 30))))
    (shm-fxhash-values h)
    (close-shm-fxhash h)
  ]
}

@defproc[(shm-fxhash->list [fxh shm-fxhash?]) (listof (cons/c fixnum? fixnum?))]{
  Returns a list of all key-value pairs (as cons cells) currently in the hash table. The order is not guaranteed.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20) (3 . 30))))
    (shm-fxhash->list h)
    (close-shm-fxhash h)
  ]
}

@defproc[(close-shm-fxhash [fxh shm-fxhash?]) void?]{
  Closes the underlying shared memory for the hash table. This releases the shared memory segment.
  After calling this, the @racket[fxh] object becomes invalid, and further operations on it will result in errors.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10))))
    (shm-fxhash-ref h 1)
    (close-shm-fxhash h)
    ;; (shm-fxhash-ref h 1) ; This would cause an error
  ]
}

@section{Hashing Utilities}

@defproc[(hashint-random-seed) fixnum?]{
  Generates a 60-bit random fixnum suitable for use as a hash seed.
}

@defproc[(make-hashint [#:n-bits n-bits fixnum?] [#:seed seed fixnum? (hashint-random-seed)]) (-> fixnum? fixnum?)]{
  Creates and returns a hash function (a procedure) that maps a fixnum key to a hash code (fixnum).
  @itemize[
    @item{@racket[n-bits]: The number of bits for the hash code, determining the range of the output. Must be between 0 and 60 (inclusive).}
    @item{@racket[seed]: The seed for the hash function. If not provided, a random seed is used.}
  ]
  This function is primarily used internally by @racket[shm-fxhash], but can be useful for understanding or debugging.
  @examples[
 #:eval (make-my-eval)
    (define my-hasher (make-hashint #:n-bits 10 #:seed 12345))
    (my-hasher 7)
    (my-hasher 100)
  ]
}

@defproc[(shm-fxhash-average-steps [fxh shm-fxhash?]) real?]{
  Calculates the average number of probes (steps) required to find a key in the hash table.
  A lower average indicates better hash distribution and fewer collisions.
  This is a diagnostic tool.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10) (2 . 20) (3 . 30))))
    (shm-fxhash-average-steps h)
    (close-shm-fxhash h)
  ]
}

@defform[#:kind "macro" (with-fast-code get-hash-code (seed n-bits) body ...)]{
  A macro used internally to define highly optimized, inlined hash code generation.
  It sets up local bindings for fixnum arithmetic and defines @racket[get-hash-code] as a macro
  that computes the hash for a given key @racket[k].
  This is an internal detail and not typically used by external consumers of the library.
}

@section{Sharing Hash Tables Across Processes}

Shared memory hash tables can be "shared" with other Racket processes by transmitting a small information structure.

@defstruct*[shm-fxhash-share ([seed fixnum?] [n-bits fixnum?] [KVname bytes?] [count fixnum?])]{
  A prefab structure containing the necessary information to locate and access an existing shared memory hash table.
  @itemize[
    @item{@racket[seed]: The hash function seed.}
    @item{@racket[n-bits]: The number of bits used for the hash table's internal storage size calculation.}
    @item{@racket[KVname]: The name of the underlying shared memory vector (a byte string).}
    @item{@racket[count]: The number of elements in the hash table.}
  ]
  This structure is @racket[#:prefab], meaning it can be easily serialized and deserialized (e.g., using @racket[racket/fasl] or @racket[shm/fasl]).
}

@defproc[(shm-fxhash->share [fxh shm-fxhash?]) shm-fxhash-share?]{
  Returns a @racket[shm-fxhash-share] structure containing the information needed to access the given shared memory hash table from another Racket process.
  @examples[
 #:eval (make-my-eval)
    (define h (make-shm-fxhash '((1 . 10))))
    (define share-info (shm-fxhash->share h))
    share-info
    (close-shm-fxhash h)
  ]
}

@defproc[(share->shm-fxhash [share shm-fxhash-share?]
                            [#:read-only? read-only? boolean? #false]
                            [#:unlink-on-exit? unlink-on-exit? boolean? #false])
         shm-fxhash?]{
  Obtains a @racket[shm-fxhash?] object from a @racket[shm-fxhash-share?] structure.
  This allows a new Racket process to attach to an existing shared memory hash table.
  @itemize[
    @item{@racket[share]: The @racket[shm-fxhash-share] structure obtained from another process.}
    @item{@racket[read-only?]: If @racket[#true], the hash table is opened for read-only access. Attempts to modify it will result in an error.}
    @item{@racket[unlink-on-exit?]: If @racket[#true], the shared memory segment will be unlinked (deleted) when the current Racket process exits. Be cautious with this if other processes are still using the shared memory.}
  ]
  @examples[
 #:eval (make-my-eval)
    (define h1 (make-shm-fxhash '((1 . 10) (2 . 20))))
    (define share-info (shm-fxhash->share h1))
    ;; In a new Racket process or thread:
    (define h2 (share->shm-fxhash share-info #:unlink-on-exit? #false)) ; Don't unlink yet
    (shm-fxhash-ref h2 1)
    (shm-fxhash-set! h2 3 30)
    (shm-fxhash-ref h1 3) ; Changes are visible in h1
    (close-shm-fxhash h2)
    (close-shm-fxhash h1) ; Now it's safe to unlink
  ]
}

@section{Serialization for @racket[shm/fasl]}

This module provides specific structures and functions to integrate with the @racket[shm/fasl] module for efficient serialization and deserialization of @racket[shm-fxhash] objects.

@defstruct*[shm-fxhash-faslable ([seed fixnum?] [n-bits fixnum?] [KVs any/c] [count fixnum?])]{
  A prefab structure used by @racket[shm/fasl] to represent a @racket[shm-fxhash] object during serialization.
  It contains the hash table's metadata and a reference to its underlying shared memory vector.
}

@defproc[(shm-fxhash->faslable [fxh shm-fxhash?]) shm-fxhash-faslable?]{
  Converts a @racket[shm-fxhash?] object into its @racket[shm-fxhash-faslable?] representation for serialization.
}

@defproc[(faslable->shm-fxhash [ffxh shm-fxhash-faslable?]) shm-fxhash?]{
  Converts a @racket[shm-fxhash-faslable?] representation back into a @racket[shm-fxhash?] object.
}
