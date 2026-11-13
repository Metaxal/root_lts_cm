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

@require[@for-label[racket/base
                    racket/dict
                    racket/fixnum
                    racket/flonum
                    ffi/unsafe
                    ffi/cvector
                    "../shared-memory.rkt"
                    "../shm-fxvector.rkt"
                    "../shm-flvector.rkt"
                    "../shm-fxhash.rkt"
                    "../fasl.rkt"]]

@title[#:style '(toc)]{shm: Shared Memory for Multi-Process Communication}
@author{Laurent Orseau}

@defmodule[shm]

The @racketmodname[shm] library provides POSIX shared-memory (@litchar{shm_open} / @litchar{mmap}) primitives and high-performance data structures for inter-process communication (IPC) across Racket processes or OS processes on Unix-like systems.

By allocating arrays and hash tables in shared memory segments identified by lightweight POSIX names (such as @litchar{#"/racket-shm-..."}), multiple Racket processes can read and update large numerical tables in place without copying data across process boundaries or incurring garbage-collection overhead.

The @racketmodname[shm] top-level module re-exports the core shared-memory primitives and data structures from the modules below:

@itemize[
  @item{@racketmodname[shm/shared-memory]: Low-level FFI wrappers for POSIX shared memory (@racket[shm-open], @racket[mmap], @racket[munmap], @racket[msync], @racket[ftruncate]) and the high-level @racket[shm] structure (@racket[make-shared-memory], @racket[get-shared-memory], @racket[close-shm], @racket[memfill]) for creating, attaching to, and managing typed shared memory segments.}
  @item{@racketmodname[shm/shm-fxvector]: Shared-memory 64-bit signed integer vectors (@racket[shm-fxvector]), providing an interface analogous to @racketmodname[racket/fixnum]'s @racket[fxvector] with sequence iteration (@racket[in-shm-fxvector]).}
  @item{@racketmodname[shm/shm-flvector]: Shared-memory 64-bit floating-point vectors (@racket[shm-flvector]), providing an interface analogous to @racketmodname[racket/flonum]'s @racket[flvector], including zero-copy wrapping of standard Racket @racket[flvector]s via @racket[flvector-as-shm-flvector].}
  @item{@racketmodname[shm/shm-fxhash]: Shared-memory hash tables (@racket[shm-fxhash]) mapping nonnegative fixnum keys to fixnum values using linear probing and multiplicative hashing, with support for cross-process attachment (@racket[shm-fxhash->share], @racket[share->shm-fxhash]) and the @racket[gen:dict] generic interface.}
  @item{@racketmodname[shm/fasl]: Fast memory-mapped binary serialization and deserialization (@racket[fast-save], @racket[fast-load], @racket[mem-write], @racket[mem-read]) that writes and reads Racket values, contiguous numerical vectors (@racket[flvector], @racket[fxvector], @racket[cvector]), and @racket[shm] / @racket[shm-fxhash] structures directly to and from @litchar{mmap}-backed files using block memory copies.}
]

@local-table-of-contents[]

@include-section["shared-memory.scrbl"]
@include-section["shm-fxvector.scrbl"]
@include-section["shm-flvector.scrbl"]
@include-section["shm-fxhash.scrbl"]
@include-section["fasl.scrbl"]
