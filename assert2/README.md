# assert2

Simple assertions with automatic printing of argument values and context for Racket.

## Features

- Automatic display of argument values on failure
- Source location in error messages
- Additional context variables with `#:with`
- Smart detection: procedure arguments are printed, syntax forms (like `or`, `and`) are not
- Suppress printing selectively with `(or ...)`

## Quick Start

```racket
(require assert2)

(define x 2)
(define y 3)

(assert (= x y))
;; =: Assertion failed
;;  arguments:
;;   x: 2
;;   y: 3
;;  in: (= x y)

;; With extra context:
(assert (= x y) #:with sum (+ x y))
```

## License

Apache-2.0
