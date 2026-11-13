# shm

High-performance shared-memory library for Racket using FFI bindings to POSIX `shm_open` and `mmap` (Linux and macOS).

## Features

- **`shm-flvector`**: Shared-memory floating-point vectors (64-bit IEEE doubles) with fast pointer operations and cross-process access.
- **`shm-fxvector`**: Shared-memory fixnum vectors (64-bit signed integers).
- **`shm-fxhash`**: Fast linear-probing hash table in shared memory with universal multiplicative hashing, supporting cross-process handle sharing.
- **IPC Management**: Easy allocation, name-based sharing, and automatic unlinking of shared memory blocks across parent and child processes.

## Quick Start

```racket
(require shm/shm-flvector)

;; Allocate a zero-initialized vector of 1,000,000 doubles in shared memory:
(define vec (make-shm-flvector 1000000))

;; Access or mutate values with high performance:
(shm-flvector-set! vec 42 3.14159)
(shm-flvector-ref vec 42) ; => 3.14159

;; Clean up:
(close-shm-flvector vec)
```

## License

Apache-2.0

