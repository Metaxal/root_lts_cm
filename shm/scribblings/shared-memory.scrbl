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
  "../shared-memory.rkt"
  (for-label racket/base
             ffi/unsafe
             "../shared-memory.rkt")
  scribble/example
]

@title{Shared Memory Primitives}
@author{Laurent Orseau}

@defmodule[shm/shared-memory]

This module provides low-level bindings to POSIX shared memory (@litchar{shm_open}, @litchar{mmap}, etc.) and a higher-level API for creating and managing shared memory segments between Racket processes.

@section{Important Notices}

@bold{Memory Leaks}: If a process creates a shared memory space, this space is @bold{not} automatically unlinked when the process terminates. This is by design, so that other processes can continue to use the shared space. However, this can lead to memory leaks if these shared spaces are not explicitly unlinked (e.g., using @racket[close-shm] or by enabling @racket[#:unlink-on-exit?]). These memory spaces are stored in RAM and will be cleared upon reboot. On Linux, you can inspect unlinked shared memory segments with @litchar{ls /dev/shm}.

@bold{Concurrency}: This library does not provide any locking or synchronization mechanisms. If multiple processes or threads write to the same memory region concurrently, the results are undefined and may lead to data corruption or "invalid memory reference" errors. It is the user's responsibility to implement proper synchronization.

@section{High-Level Shared Memory API}

This API provides a convenient way to create, share, and manage memory segments.

@defstruct*[shm ([name (or/c bytes? #f)]
                 [ptr (or/c cpointer? #f)]
                 [bytes-length exact-nonnegative-integer?]
                 [ctype ctype?]
                 [length exact-nonnegative-integer?]
                 [made? boolean?])]{
  A structure representing a shared memory segment. It is typically created by @racket[make-shared-memory] or @racket[get-shared-memory]. The fields are mutable and are modified by functions like @racket[close-shm].

  @itemize[
    @item{@racket[name]: The POSIX name of the shared memory object (e.g., @litchar{/racket-shm-....}). It is @racket[#f] if the object has been unlinked.}
    @item{@racket[ptr]: A cpointer to the start of the mapped memory region. It is @racket[#f] if the memory has been unmapped.}
    @item{@racket[bytes-length]: The total size of the memory segment in bytes.}
    @item{@racket[ctype]: The FFI C-type of the elements stored in the segment (e.g., @racket[_double], @racket[_int64]).}
    @item{@racket[length]: The number of elements of type @racket[ctype] that can be stored in the segment.}
    @item{@racket[made?]: A boolean indicating whether this process created the shared memory segment (@racket[#true]) or just attached to an existing one (@racket[#false]). This is used as the default for whether to unlink the segment on close.}
  ]
}

@defproc[(make-shared-memory [ctype ctype?]
                             [len exact-nonnegative-integer?]
                             [#:unlink-on-exit? unlink? boolean? #true])
         shm?]{
  Creates a new shareable memory space with @racket[len] elements of type @racket[ctype]. The memory is initialized to all zeros.

  If @racket[unlink?] is true (the default), a @tech[#:doc '(lib "scribblings/reference/reference.scrbl") #:key "plumbers"]{plumber} is used to automatically unlink the shared memory segment when the Racket process exits. This should be used with caution if other processes are intended to outlive the creating process.

  Returns a @racket[shm] object representing the new segment.
  @examples[
    #:eval (make-base-eval '(require shm/shared-memory ffi/unsafe))
    (define sham (make-shared-memory _double 10))
    (shm-length sham)
    (shm-ref sham 0)
    (close-shm sham)
  ]
}

@defproc[(get-shared-memory [name bytes?]
                            [ctype ctype?]
                            [#:read-only? read-only? boolean? #false]
                            [#:unlink-on-exit? unlink? boolean? #false])
         shm?]{
  Attaches to an existing shared memory space identified by @racket[name]. The name should be obtained from the @racket[shm-name] field of a @racket[shm] object created by @racket[make-shared-memory].

  If @racket[read-only?] is true, the memory is mapped with read-only permissions.
  The @racket[#:unlink-on-exit?] flag behaves the same as in @racket[make-shared-memory].
}

@defproc[(close-shm [sham shm?] [#:unlink? unlink? boolean? (shm-made? sham)]) void?]{
  Closes a shared memory segment by unmapping it (@racket[munmap]) and optionally unlinking it (@racket[shm_unlink]).

  After this call, the @racket[ptr] field of @racket[sham] is set to @racket[#f], and any further access will cause an error.

  By default, the segment is unlinked only if it was created by the current process (i.e., if @racket[(shm-made? sham)] is true). Unlinking a segment destroys it, preventing any other process from attaching to it. The memory is freed once all processes have unmapped it.
}

@defproc[(shm-ref [sham shm?] [i exact-nonnegative-integer?]) any/c]{
  Reads the value at index @racket[i] from the shared memory segment. The value is interpreted according to the segment's @racket[ctype].
  This is a generic but potentially slow accessor. For performance-critical code, use specialized wrappers like those in @racketmodname[shm/shm-fxvector] or @racketmodname[shm/shm-flvector].
}

@defproc[(shm-set! [sham shm?] [i exact-nonnegative-integer?] [x any/c]) void?]{
  Writes the value @racket[x] to index @racket[i] in the shared memory segment. The value is converted according to the segment's @racket[ctype].
  Like @racket[shm-ref], this is a generic but potentially slow operation.
}

@defproc[(shm-zero! [sham shm?]) void?]{
  Fills the entire shared memory segment with zeros.
}

@defproc[(shm-munmap [sham shm?]) void?]{
  Unmaps the memory region for the given @racket[shm] object, but does not unlink the underlying POSIX object. This makes the memory inaccessible to the current process but allows other processes to continue using it. It also allows the current process to re-map it later.
}

@defproc[(shm-unlink [sham shm?]) void?]{
  Unlinks the underlying POSIX shared memory object. This effectively deletes the shared segment. Any process that has the memory mapped can continue to use it, but no new processes can attach. The memory is freed once all processes have unmapped it.
}

@defproc[(close-on-exit! [sham shm?]) void?]{
  Registers the @racket[shm] object with a  @tech[#:doc '(lib "scribblings/reference/reference.scrbl") #:key "plumbers"]{plumber} to ensure @racket[close-shm] is called when the Racket process exits. This is called by default by @racket[make-shared-memory] and @racket[get-shared-memory] when @racket[#:unlink-on-exit?] is true.
}

@section{Low-Level POSIX Wrappers}

These functions provide a more direct interface to the underlying POSIX system calls. They are intended for advanced use.

@defproc[(mmap [#:file-descriptor fd integer?]
               [#:addr addr (or/c #f cpointer?) #f]
               [#:length len exact-nonnegative-integer?]
               [#:prot-flags prot-flags (or/c symbol? (listof symbol?)) 'PROT_READ]
               [#:offset offset exact-nonnegative-integer? 0]
               [#:flags flags (or/c symbol? (listof symbol?)) 'MAP_PRIVATE])
         (or/c cpointer? #f)]{
  A wrapper for the @litchar{mmap} system call. Maps @racket[len] bytes from the file descriptor @racket[fd] into memory.
  The @racket[prot-flags] can be a symbol or list of symbols, such as @racket['PROT_READ], @racket['PROT_WRITE].
  The @racket[flags] can be a symbol or list of symbols, such as @racket['MAP_SHARED], @racket['MAP_PRIVATE].
}

@defproc[(munmap [ptr cpointer?] [len exact-nonnegative-integer?]) void?]{
  A wrapper for the @litchar{munmap} system call. Unmaps the memory region pointed to by @racket[ptr].
}

@defproc[(msync [ptr cpointer?] [len exact-nonnegative-integer?] [flags (or/c symbol? (listof symbol?))]) integer?]{
  A wrapper for the @litchar{msync} system call. Synchronizes a mapped memory region with its underlying file.
  Flags can include @racket['MS_SYNC], @racket['MS_ASYNC], or @racket['MS_INVALIDATE].
}

@defproc[(shm-open [#:name name bytes?]
                   [#:flags flags (or/c symbol? (listof symbol?))]
                   [#:mode mode integer? #o600])
         integer?]{
  A wrapper for the @litchar{shm_open} system call. Creates and opens a new, or opens an existing, POSIX shared memory object.
  The @racket[name] must be a byte string starting with @litchar{/} and containing no other slashes.
  Flags can include @racket['O_RDWR], @racket['O_CREAT], etc.
  Returns a file descriptor.
}

@defproc[(shm-unlink-name [name bytes?]) void?]{
  A wrapper for the @litchar{shm_unlink} system call. Removes the shared memory object specified by @racket[name].
}

@defproc[(ftruncate [fd integer?] [n-bytes exact-nonnegative-integer?]) void?]{
  A wrapper for the @litchar{ftruncate} system call. Truncates the file referred to by the file descriptor @racket[fd] to a size of @racket[n-bytes]. This is used to set the size of a new shared memory object.
}

@defproc[(close-fd [fd integer?]) void?]{
  A wrapper for the @litchar{close} system call. Closes a file descriptor.
}

@section{Memory Utilities}

@defproc[(memfill [ptr cpointer?]
                  [v any/c]
                  [len exact-nonnegative-integer?]
                  [ctype ctype?]
                  [#:offset offset exact-nonnegative-integer? 0])
         void?]{
  Fills a region of memory with a repeated value. It starts at @racket[ptr] (plus an optional @racket[offset] in units of @racket[ctype]) and fills @racket[len] elements of type @racket[ctype] with the value @racket[v].
  This is more general than @litchar{memset}, which can only fill with byte values. It works by repeatedly doubling the size of a copied memory segment.
}
