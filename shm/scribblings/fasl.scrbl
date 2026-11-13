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
  "../fasl.rkt"
  (for-label racket/base
             racket/fixnum
             racket/flonum
             ffi/unsafe
             ffi/cvector
             "../shared-memory.rkt"
             "../shm-fxvector.rkt"
             "../shm-flvector.rkt"
             "../shm-fxhash.rkt"
             "../fasl.rkt")
  scribble/example
]
@(define (make-my-eval)
   (make-base-eval '(require shm/fasl shm/shm-flvector shm/shm-fxhash racket/file)))

@title{Fast Memory-Mapped Serialization}
@author{Laurent Orseau}

@defmodule[shm/fasl]

This module provides fast binary serialization and deserialization to and from memory-mapped files or raw memory pointers. Its design is based on @racketmodname[racket/fasl], but unlike @racketmodname[racket/fasl], @racketmodname[shm/fasl] operates directly on @racket[mmap]-backed memory regions and uses contiguous block @litchar{memcpy} transfers for @racket[flvector], @racket[fxvector], @racket[cvector], @racket[shm], and @racket[shm-fxhash] objects.

@section{Supported Types and Limitations}

@racketmodname[shm/fasl] supports serializing and deserializing the following types:
@itemize[
  @item{Booleans (@racket[#true], @racket[#false]), @racket['()], @racket[(void)], @racket[eof], bytes (@racket[0]--@racket[255]), @racket[fixnum?]s, and @racket[flonum?]s.}
  @item{@racket[bytes?], @racket[string?], @racket[symbol?] (always interned via @racket[string->symbol] upon deserialization), and @racket[keyword?].}
  @item{@racket[list?]s, @racket[pair?]s, and @racket[vector?]s.}
  @item{@racket[fxvector?]s, @racket[flvector?]s, and @racket[cvector?]s.}
  @item{@racket[shm?] segments (restored as a newly allocated @racket[shm-fxvector] for @racket[_int64], @racket[shm-flvector] for @racket[_double], or @racket[shm] for other C types) and @racket[shm-fxhash?] tables.}
  @item{@racket[#:prefab] structures.}
]

@bold{Notes and Limitations}:
@itemize[
  @item{The binary format is specific to @racketmodname[shm/fasl] and is @bold{not} compatible with @racketmodname[racket/fasl].}
  @item{Shared or cyclic graph structures are not preserved.}
  @item{Uninterned or unreadable symbols are deserialized as ordinary interned symbols.}
  @item{Deserializing a @racket[shm] or @racket[shm-fxhash] object allocates a new shared-memory segment in the calling process.}
]

@section{File Serialization}

@defproc[(fast-save [obj any/c]
                    [f path-string?]
                    [#:exists exists symbol? 'error]
                    [#:permissions permissions integer? #o600]
                    [#:replace-permissions? replace-permissions? boolean? #false])
         void?]{
  Serializes @racket[obj] to the file @racket[f] using @racket[mmap]. First computes the exact byte size via a dry run of @racket[mem-write], truncates and maps @racket[f] into memory, writes @racket[obj] directly into the mapped buffer, and flushes changes with @racket[msync] before unmapping.

  The @racket[#:exists], @racket[#:permissions], and @racket[#:replace-permissions?] arguments have the same meaning as in @racket[open-output-file].
  @examples[
    #:eval (make-my-eval)
    (define tmp (make-temporary-file))
    (define v (shm-flvector 1.5 2.5 3.5))
    (fast-save (list 'test v) tmp #:exists 'replace)
    (define loaded (fast-load tmp))
    (car loaded)
    (shm-flvector-ref (cadr loaded) 1)
    (close-shm-flvector (cadr loaded))
    (close-shm-flvector v)
    (delete-file tmp)
  ]
}

@defproc[(fast-load [f path-string?]) any/c]{
  Maps the file @racket[f] into memory with read-only permissions and deserializes the stored value using @racket[mem-read].
}

@section{Raw Memory Serialization}

@defproc[(mem-write [v any/c]
                    [ptr-dst (or/c cpointer? #f) #f]
                    [bytes-len (or/c exact-nonnegative-integer? #f) #f])
         exact-nonnegative-integer?]{
  Serializes @racket[v] into raw memory starting at @racket[ptr-dst] and returns the total number of bytes written.

  If @racket[bytes-len] is @racket[#f] (the default), @racket[mem-write] performs a dry run without writing to memory and returns the exact number of bytes required to serialize @racket[v]. When @racket[bytes-len] is provided, @racket[ptr-dst] must be a valid @racket[cpointer?] and an error is raised if the serialized representation exceeds @racket[bytes-len] bytes.
}

@defproc[(mem-read [ptr-src cpointer?]
                   [#:bytes-len bytes-len (or/c exact-nonnegative-integer? #f) #f])
         any/c]{
  Deserializes and returns a value from raw memory starting at @racket[ptr-src]. If @racket[bytes-len] is provided, verifies that no more than @racket[bytes-len] bytes are read.
}
