# progress-bar

A simple, customizable text-based progress bar for Racket console applications.

## Features

- ETA (Estimated Time of Arrival) and elapsed time display
- 8-step unicode block characters for smooth visual progress
- Throttled updates to prevent console flooding
- `in-progress` sequence wrapper for easy use with `for` loops
- Configurable: bar length, ratio display, delay between updates

## Quick Start

```racket
(require progress-bar)

;; Wrap any sequence with in-progress for automatic progress display
(for ([i (in-progress (in-range 10000))])
  (sleep 0.0005))
```

Example output:
```
 5359/10000 ( 53.6%)▕██████████▊         ▏2.7s / 5.1s (eta: 2.4s)
```

For more control:
```racket
(require progress-bar)

(define total 10000)
(define pg (make-progress-bar #:total total))

(for ([i (in-range total)])
  (update-progress-bar! pg #:n (+ i 1))
  (sleep 0.0007))
(update-progress-bar! pg #:n total #:force? #t) ; display 100%

(sleep 1)
(clear-progress-bar pg) ; clean up the line
```

## License

Apache-2.0
