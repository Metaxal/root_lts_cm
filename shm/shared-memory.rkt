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

;; POSIX shared memory (`shm_open` / `mmap`) wrappers for Racket CS.
;;
;; NOTICE (memory leaks): If a process creates a shared memory space via `shm`,
;; this space is NOT automatically `unlink`ed when the process terminates (so that other processes
;; can still use this space).
;; This can create memory leaks if these shared spaces are not unlinked.
;; These memory spaces will be cleared upon reboot however, as they are not stored on disk, but in
;; RAM.
;; Also, the process's memory mappings created with `mmap` are automatically `munmap`ped when the
;; process terminates.
;;
;; Use `ls /dev/shm` on Linux to inspect shared memory segments that have not been unlinked.

;; NOTICE: If you get "invalid memory reference" errors, one possible explanation
;; is concurrent writes to the same page (not necessarily the same index) across
;; different processes without synchronization.

;; NOTICE (Windows compatibility):
;; - Works on Windows under WSL (Windows Subsystem for Linux), which supports POSIX shared memory.
;; - Native Windows is not supported (lacks POSIX `shm_open` / `mmap`).

(require ffi/unsafe
         ffi/unsafe/port
         racket/os
         define2)

(provide (struct-out shm)
         make-shared-memory
         get-shared-memory
         close-shm
         shm-ref
         shm-set!
         shm-zero!
         shm-munmap
         shm-unlink
         close-on-exit!
         mmap
         munmap
         msync
         shm-open
         shm-unlink-name
         ftruncate
         close-fd
         memfill)

;====================;
;=== FFI mappings ===;
;====================;

(define is-mac? (eq? (system-type) 'macosx))

(define _mode_t _uint)

(define strerror
  (get-ffi-obj 'strerror #f (_fun _int -> _string)))

(define (report-error where [result #f])
  (define errno (saved-errno))
  (define str (strerror errno))
  (if result
      (error where "~a (errno: ~s result: ~s)" str errno result)
      (error where "~a (errno: ~s)" str errno)))

;::::::::::;
;:: Mmap ::;
;::::::::::;

;;; See `man mmap`.

(define _prot_flags
  (_bitmask '(PROT_NONE  = 0 ; Pages may not be accessed
              PROT_READ  = 1
              PROT_WRITE = 2
              PROT_EXEC  = 4)))

(define _mmap_flags
  (if is-mac?
      ;; macOS (Darwin <sys/mman.h>)
      (_bitmask '(MAP_SHARED    = #x0001 ; to sync with file
                  MAP_PRIVATE   = #x0002 ; copy-on-write
                  MAP_FIXED     = #x0010
                  MAP_NORESERVE = #x0040
                  MAP_ANONYMOUS = #x1000))
      ;; Linux (<bits/mman-linux.h>)
      (_bitmask '(MAP_SHARED    = #x00001 ; to sync with file
                  MAP_PRIVATE   = #x00002 ; copy-on-write
                  MAP_FIXED     = #x00010
                  MAP_ANONYMOUS = #x00020 ; Not properly supported
                  MAP_GROWSDOWN = #x00100
                  MAP_LOCKED    = #x02000
                  MAP_NORESERVE = #x04000
                  MAP_POPULATE  = #x08000
                  MAP_NONBLOCK  = #x10000
                  MAP_STACK     = #x20000
                  MAP_HUGETLB   = #x40000))))

(define _mmap
  (get-ffi-obj 'mmap #f
               (_fun #:save-errno 'posix
                     #;addr:   _pointer
                     #;length: _ssize
                     #;prot:   _prot_flags
                     #;flags:  _mmap_flags
                     #;fd:     _int
                     #;offset: _int64
                     -> _pointer)))

(define (mmap #:file-descriptor fd
              #:addr [addr #f]
              #:length len
              #:prot-flags [prot-flags 'PROT_READ]
              #:offset [offset 0]
              #:flags [flags 'MAP_PRIVATE])
  (unless (exact-nonnegative-integer? len)
    (raise-argument-error 'mmap "exact-nonnegative-integer?" len))
  (cond
    [(= len 0) #f]
    [else
     (define ptr (_mmap addr len prot-flags flags fd offset))
     ;; POSIX mmap returns MAP_FAILED ((void*)-1) on failure; #f indicates NULL.
     (define result (if ptr (cast ptr _pointer _intptr) -1))
     (when (= result -1) (report-error 'mmap result))
     ptr]))

(define _munmap
  (get-ffi-obj 'munmap #f
               (_fun #:save-errno 'posix _pointer _ssize -> _int)))

(define (munmap ptr len)
  (unless (exact-nonnegative-integer? len)
    (raise-argument-error 'munmap "exact-nonnegative-integer?" len))
  (when (> len 0)
    (define result (_munmap ptr len))
    (unless (zero? result) (report-error 'munmap result))))

;:::::::::::;
;:: Msync ::;
;:::::::::::;

;;; See `man msync`.

(define _msync_flags
  (if is-mac?
      ;; macOS (Darwin <sys/mman.h>): 0x0004 is MS_KILLPAGES; MS_SYNC is 0x0010.
      (_bitmask '(MS_ASYNC      = #x0001
                  MS_INVALIDATE = #x0002
                  MS_SYNC       = #x0010))
      ;; Linux (<bits/mman-linux.h>)
      (_bitmask '(MS_ASYNC      = 1
                  MS_INVALIDATE = 2
                  MS_SYNC       = 4))))

(define _msync
  (get-ffi-obj 'msync #f
               (_fun #:save-errno 'posix
                     #;addr: _pointer
                     #;length: _ssize
                     #;flags: _msync_flags
                     -> _int)))

(define (msync ptr len flags)
  (define res (_msync ptr len flags))
  (when (= res -1) (report-error 'msync))
  res)

;:::::::::;
;:: Shm ::;
;:::::::::;

;;; See `man shm_open`.

(define _shm_open_flags
  (if is-mac?
      ;; macOS (Darwin / BSD) FFI flags (from Apple SDK fcntl.h)
      (_bitmask '(O_RDONLY = 0
                  O_RDWR   = 2
                  O_CREAT  = #x0200
                  O_EXCL   = #x0800
                  O_TRUNC  = #x0400))
      ;; Linux POSIX flags
      (_bitmask '(O_RDONLY = #o0000000
                  O_RDWR   = #o0000002
                  O_CREAT  = #o0000100
                  O_EXCL   = #o0000200
                  O_TRUNC  = #o0001000))))

(define _shm_open
  (get-ffi-obj 'shm_open #f
               (_fun #:save-errno 'posix
                     #;name:  _bytes/nul-terminated
                     #;flags: _shm_open_flags
                     #;mode:  _mode_t
                     -> _int)))

(define slash-int (char->integer #\/))

(define (check-filename where name)
  (unless (and (= (bytes-ref name 0) slash-int)
               (< (bytes-length name) 256)
               (for/and ([b (in-bytes name 1)]) (not (= b slash-int))))
    (raise-argument-error
     where
     (string-append "A byte string of length at most 255, starting with / and followed by one"
                    " or more characters that are not /. ")
     name)))


(module+ test
  (check-not-exn (λ () (check-filename 'here #"/racket-mmap-1732028412183-847642717-0"))))

;; mode: default is #o600 (octal): read/write by owner.
(define (shm-open #:name name #:flags flags #:mode [mode #o600])
  (check-filename 'shm-open name)
  (define fd (_shm_open name flags mode))
  (when (= fd -1) (report-error 'shm-open))
  fd)

(define _shm_unlink
  (get-ffi-obj 'shm_unlink #f (_fun #:save-errno 'posix #;name: _bytes/nul-terminated -> _int)))

(define (shm-unlink-name name)
  (check-filename 'shm-unlink name)
  (define res (_shm_unlink name))
  (when (= res -1) (report-error 'shm-unlink)))

(define _ftruncate
  (get-ffi-obj 'ftruncate #f (_fun #:save-errno 'posix #;fd: _int #;length: _ssize -> _int)))

(define (ftruncate fd n-bytes)
  (define res (_ftruncate fd n-bytes))
  (when (= res -1) (report-error 'ftruncate)))


(define _close_fd
  (get-ffi-obj 'close #f (_fun #:save-errno 'posix #;fd _int -> _int)))

(define (close-fd fd)
  (define res (_close_fd fd))
  (when (= res -1) (report-error 'close-fd)))

;====================;
;=== Memory utils ===;
;====================;

;; `memset` doesn't allow to set values other than bytes, so we define
;; a workaround that's (only) log2(len) slower.
;; (There's an implicit test in shm-fxvector)
(define (memfill ptr #:? [offset 0] v len ctype)
  (let ([ptr (ptr-add ptr offset ctype)])
    (when (> len 0)
      (ptr-set! ptr ctype v))
    ;; First fill the first cell with v, then repeatedly copy by doubling the length of the copied
    ;; segment until the whole vector is filled.
    (when (> len 1)
      (let loop ([idx 1])
        (define next-idx (min len (* 2 idx)))
        (memcpy ptr idx ptr 0 (- next-idx idx) ctype)
        (unless (= idx len)
          (loop next-idx))))))

;=====================;
;=== Shared memory ===;
;=====================;

;; name : A byte string of length at most 255, starting with / and followed by one or more characters
;;   that are not /
;; ptr : reference to memory segment.
;;   Set to #f when shm is closed.
;; bytes-length : length in bytes of the mapped memory segment.
;;   Set to 0 when shm is closed.
;; ctype : type of the data used for -ref and -set!
;; length : number of elements of type ctype
;;   Set to 0 when shm is closed.
;; made? : whether this shm is the result of creating a shared memory space (via `make-shared-memory`)
;; Once unmapped, the ptr is set to #f (corresponds to NULL in C)
;; Once unlinked, the name is set to #f
(struct shm ([name #:mutable] [ptr #:mutable] [bytes-length #:mutable] ctype [length #:mutable] made?)
  #:transparent)

;; Generic accessor (for performance-critical code, prefer shm-flvector / shm-fxvector).
(define (shm-ref sham i)
  (unless (< -1 i (shm-length sham))
    (raise-argument-error
     'shm-ref (format "integer between 0 and ~a" (- (shm-length sham) 1)) i))
  (ptr-ref (shm-ptr sham) (shm-ctype sham) i))

;; Generic mutator (for performance-critical code, prefer shm-flvector / shm-fxvector).
(define (shm-set! sham i x)
  (unless (< -1 i (shm-length sham))
    (raise-argument-error
     'shm-set! (format "integer between 0 and ~a" (- (shm-length sham) 1)) i))
  (ptr-set! (shm-ptr sham) (shm-ctype sham) i x))

(define (shm-zero! sham)
  (memset (shm-ptr sham) 0 (shm-length sham) (shm-ctype sham)))


(define shared-idx 0) ; just to reduce even further the chances of collisions
(define name-prefix "racket-shm")

;; Creates a new shareable memory space with `len` elements of type `ctype`.
;; Initialized to 0.
;; Returns a `shm` object.
;; If `unlink` is not `#f`, then the shared memory space is unlinked on program exit.
;;   Make sure no other program is using the shared memory space when it is unlinked!
(define (make-shared-memory ctype len #:unlink-on-exit? [unlink? #true])
  (unless (exact-nonnegative-integer? len)
    (raise-argument-error 'make-shared-memory "exact-nonnegative-integer?" len))
  (define name
    (string->bytes/utf-8
     (if is-mac?
         ;; macOS has a strict 30-character limit for POSIX shared memory names!
         ;; - 40 bits of microseconds = 10 hex characters (covers a 34.8 years rollover cycle)
         ;; - Guaranteed 6 hex characters of random entropy by bounding range to [0x100000, 0xffffff]
         ;; e.g. "/m-54321-0-1a876943bb-bb38a0" is ~28 chars, completely unique and safe.
         (format "/m-~a-~a-~a-~a"
                 (getpid)
                 shared-idx
                 (number->string (modulo (inexact->exact (floor (* 1000 (current-inexact-milliseconds)))) (expt 2 40)) 16)
                 (number->string (+ 1048576 (random 15728640)) 16))
         ;; Linux standard prefix (highly unique naming useful for determinism):
         (format "/~a-~a-~a-~a-~a"
                 name-prefix
                 (getpid)
                 shared-idx
                 (inexact->exact (floor (* 1000 (current-inexact-milliseconds))))
                 (random (expt 2 31))))))
  (set! shared-idx (+ 1 shared-idx))

  (define fd (shm-open #:name name #:flags '(O_RDWR O_CREAT O_EXCL)))

  ;; Create the 'file' with the specified number of bytes. All bytes are 0.
  (define n-bytes (* (ctype-sizeof ctype) len))
  (define ptr
    (with-handlers ([(λ (_) #t)
                     (λ (e)
                       (close-fd fd)
                       (shm-unlink-name name)
                       (raise e))])
      (ftruncate fd n-bytes)
      (mmap #:file-descriptor fd
            #:length n-bytes
            #:prot-flags '(PROT_READ PROT_WRITE)
            #:flags 'MAP_SHARED)))
  ;; File descriptor can now be closed without affecting the memory mapping
  (close-fd fd)

  (define sham (shm name ptr n-bytes ctype len #;made?: #true))
  (when unlink? (close-on-exit! sham)) ; for freeing up the shared memory space

  sham)

;; Shares an *existing* memory space, where name is obtained from a shm that was the result of
;; `make-shared-memory`.
;; unlink: See `make-shared-memory`.
(define (get-shared-memory name ctype
                           #:read-only? [read-only? #false]
                           #:unlink-on-exit? [unlink? #false])

  (define fd (shm-open #:name name #:flags (if read-only? 'O_RDONLY 'O_RDWR)))

  ;; All this to get the file size:
  (define-values (in out)
    (if read-only?
        (values (unsafe-file-descriptor->port fd name '(read)) #f)
        (unsafe-file-descriptor->port fd name '(read write))))
  (define n-bytes 0)
  (define len 0)
  (define ptr
    (dynamic-wind
     void
     (λ ()
       (define stats (port-file-stat in))
       (set! n-bytes (hash-ref stats 'size))
       (define elem-size (ctype-sizeof ctype))
       (define-values (q r) (quotient/remainder n-bytes elem-size))
       (unless (zero? r)
         (error 'get-shared-memory
                "Shared memory ~a byte size (~a) is not a multiple of ctype size (~a)"
                name n-bytes elem-size))
       (set! len q)
       (mmap #:file-descriptor fd
             #:length n-bytes
             #:prot-flags (if read-only? 'PROT_READ '(PROT_READ PROT_WRITE))
             #:flags 'MAP_SHARED))
     (λ ()
       (when out (close-output-port out))
       ;; File descriptor can now be closed without affecting the memory mapping
       ;; Closing the ports also closes the file descriptor (see docs for unsafe-file-descriptor->port)
       (close-input-port in))))

  (define sham (shm name ptr n-bytes ctype len #;made?: #false))
  (when unlink? (close-on-exit! sham)) ; for freeing up shared memory space

  sham)

;:::::::::::::::::;
;:: Cleaning up ::;
;:::::::::::::::::;

;; Makes (almost) sure that the shared memory space is unlinked once the racket instance terminates.
;; There are some caveats though, like breaks or exceptions.
;; Note that this can require some time at program exit.
(define (close-on-exit! sham)
  (void (plumber-add-flush! (current-plumber) (λ (handle) (close-shm sham #:unlink? #true)))))

(define (shm-unlink sham)
  (define name (shm-name sham))
  (when name
    (shm-unlink-name name)
    (set-shm-name! sham #f)))

(define (shm-munmap sham)
  (define ptr (shm-ptr sham))
  (when ptr
    (munmap ptr (shm-bytes-length sham))
    ;; Set the ptr to null so that any further attempt to unmmap doesn't cause issues, if for example
    ;; the same memory segment was allocated by another shm.
    ;; Any attempt to access the memory segment will also fail.
    (set-shm-ptr! sham #f)
    (set-shm-length! sham 0)
    (set-shm-bytes-length! sham 0)))

;; Note: unlink is called automatically on program exit (via plumbers), but since
;; GC will-executors are not used (a `shm` struct may become GC-unreachable while
;; its raw `shm-ptr` is still in use, causing premature `munmap`), `munmap` is NOT
;; called automatically on garbage collection.
;; Therefore, in long-running sessions (like DrRacket), `close-shm` MUST be called
;; manually to avoid shared memory leaks!
(define (close-shm sham #:unlink? [unlink? (shm-made? sham)])
  (shm-munmap sham)
  ;; unlink will prevent every other map with the same name to use the shared memory.
  ;; NOTICE: Make sure that all other shared mmaps are munmap'ed too!
  (when unlink? (shm-unlink sham)))

;=============;
;=== Tests ===;
;=============;

(module+ test
  (require rackunit)
  (define -pi -3.141592653589793)
  ;; Create, write, read, share, close
  (let ()
    (define sham (make-shared-memory _double 10))
    (check-equal? (shm-ref sham 2) 0.0)
    (shm-set! sham 2 -pi)
    (check-equal? (shm-ref sham 2) -pi)
    (check-exn exn:fail? (λ () (shm-ref sham 12)))
    (let ([sham (get-shared-memory (shm-name sham) _double)])
      (check-equal? (shm-ref sham 2) -pi)
      (close-shm sham))
    (close-shm sham))

  ;; 0-length
  (let ()
    (define sham (make-shared-memory _int 0))
    (check-not-exn (λ () (close-shm sham))))

  ;; Verify #:unlink-on-exit? on get-shared-memory honors both #false and #true via plumber flush
  (let ()
    (define p1 (make-plumber))
    (define p2 (make-plumber))
    (define owner (make-shared-memory _double 4 #:unlink-on-exit? #false))
    (define name (shm-name owner))
    (define attached-keep
      (parameterize ([current-plumber p1])
        (get-shared-memory name _double #:unlink-on-exit? #false)))
    (plumber-flush-all p1)
    (close-shm attached-keep)
    ;; Segment must still exist because attached-keep had #:unlink-on-exit? #false
    (define attached-unlink
      (parameterize ([current-plumber p2])
        (get-shared-memory name _double #:unlink-on-exit? #true)))
    (plumber-flush-all p2)
    ;; Segment must now be unlinked by p2's flush
    (check-exn exn:fail? (λ () (get-shared-memory name _double)))
    (shm-munmap owner)))
