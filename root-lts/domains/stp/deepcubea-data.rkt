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

;; On-demand downloader and converter for the DeepCubeA Sliding Tile Puzzle
;; test benchmarks (`puzzle15` 4x4, `puzzle24` 5x5, `puzzle35` 6x6, `puzzle48` 7x7)
;; hosted in https://github.com/forestagostinelli/DeepCubeA.
;;
;; DeepCubeA represents the solved NxN board with tiles 1..(N^2-1) followed by
;; the blank (0) in the bottom-right corner, whereas our STP domain places the
;; blank (0) in the top-left corner followed by 1..(N^2-1). Applying a 180-degree
;; board rotation (`reverse`) and relabeling non-blank tiles `t -> N^2 - t` is an
;; exact graph isomorphism between the two state spaces (preserving solvability,
;; Manhattan distance, and optimal solution length for all N).

(require file/sha1
         racket/file
         racket/list
         racket/path
         define2
         "../../from-lts-cm/data.rkt"
         "stp.rkt")

(provide deepcubea-commit
         (struct-out deepcubea-stp-spec)
         deepcubea-stp-spec-ref
         deepcubea-stp-test-url
         current-deepcubea-stp-test-url-fn
         deepcubea-stp-tile-isomorphism
         parse-deepcubea-stp-pickle-bytes
         extract-deepcubea-stp-boards
         ensure-deepcubea-stp-test-file)

(define deepcubea-commit "919489f14ecbbc80dc1bf1539ac0a462ffaca7c5")

(struct deepcubea-stp-spec (size name n-total tile-bytes sha256) #:transparent)

(define deepcubea-stp-specs
  (list
   (deepcubea-stp-spec 4 "puzzle15" 500 8 "a9893b09be81b0a219dd3704af7a65c444c963a63623dac1a1de2b37372c2e28")
   (deepcubea-stp-spec 5 "puzzle24" 496 1 "2e45038fbf23baef5034a4a8cbec5bfeabe3cca78b2c1ca647055eca4bc8303c")
   (deepcubea-stp-spec 6 "puzzle35" 500 1 "5fc3d44aeb4221ee188deac3b6ed877aa00f28b232c94a1491e172598c2f81e4")
   (deepcubea-stp-spec 7 "puzzle48" 500 1 "38f4a35d9afd3c8957fc583639c2a0ef82da401dc9eacc673d0aa2b28a645c63")))

(define (deepcubea-stp-spec-ref size)
  (or (for/first ([s (in-list deepcubea-stp-specs)]
                  #:when (= (deepcubea-stp-spec-size s) size))
        s)
      (error 'deepcubea-stp-spec-ref
             "No DeepCubeA STP test set available for size ~ax~a (supported sizes: 4, 5, 6, 7)"
             size size)))

(define (deepcubea-stp-test-url size)
  (define spec (deepcubea-stp-spec-ref size))
  (format "https://raw.githubusercontent.com/forestagostinelli/DeepCubeA/~a/data/~a/test/data_0.pkl"
          deepcubea-commit
          (deepcubea-stp-spec-name spec)))

(define current-deepcubea-stp-test-url-fn
  (make-parameter deepcubea-stp-test-url))

;; Maps a DeepCubeA NxN tile list (goal: 1..N^2-1, 0) onto our NxN STP
;; representation (goal: 0, 1..N^2-1) via 180-degree rotation + tile relabeling.
(define (deepcubea-stp-tile-isomorphism tiles #:! size)
  (define n2 (* size size))
  (unless (= (length tiles) n2)
    (error 'deepcubea-stp-tile-isomorphism
           "Expected ~a tiles for ~ax~a board, got ~a" n2 size size (length tiles)))
  (unless (equal? (sort tiles <) (range n2))
    (error 'deepcubea-stp-tile-isomorphism
           "Tiles are not a permutation of 0..~a: ~v" (- n2 1) tiles))
  (define converted
    (for/list ([t (in-list (reverse tiles))])
      (if (= t 0) 0 (- n2 t))))
  (unless (valid-stp-list? converted)
    (error 'deepcubea-stp-tile-isomorphism
           "Converted ~ax~a STP board has unsolvable parity: ~v" size size converted))
  converted)

(define (decode-tile-payload payload #:! n2 #:! tile-bytes)
  (cond
    [(= tile-bytes 1)
     (bytes->list payload)]
    [(= tile-bytes 8)
     (for/list ([k (in-range n2)])
       (define off (* k 8))
       (integer-bytes->integer payload #t #f off (+ off 8)))]
    [else
     (error 'decode-tile-payload "Unsupported tile byte width: ~a" tile-bytes)]))

;; Extracts all NumPy `tiles` payloads from DeepCubeA's Pickle v4 STP test files.
;; Each `NPuzzleState` encodes its `tiles` ndarray payload inside the exact 5-byte frame:
;;   0x89 (NEWFALSE) 0x43 ('C' = SHORT_BINBYTES) <payload-len> <payload> 0x94 (MEMOIZE) 0x74 (TUPLE)
(define (parse-deepcubea-stp-pickle-bytes bts #:! size #:! tile-bytes #:! expected-count)
  (define n2 (* size size))
  (define payload-len (* n2 tile-bytes))
  (unless (< payload-len 256)
    (error 'parse-deepcubea-stp-pickle-bytes
           "Payload length ~a exceeds SHORT_BINBYTES maximum (255)" payload-len))
  (define frame-len (+ 3 payload-len 2))
  (define len (bytes-length bts))
  (define raw-boards
    (let loop ([i 0] [acc '()])
      (cond
        [(> (+ i frame-len) len) (reverse acc)]
        [(and (= (bytes-ref bts i) #x89)
              (= (bytes-ref bts (+ i 1)) #x43)
              (= (bytes-ref bts (+ i 2)) payload-len)
              (= (bytes-ref bts (+ i 3 payload-len)) #x94)
              (= (bytes-ref bts (+ i 4 payload-len)) #x74))
         (define payload (subbytes bts (+ i 3) (+ i 3 payload-len)))
         (loop (+ i frame-len)
               (cons (decode-tile-payload payload #:n2 n2 #:tile-bytes tile-bytes) acc))]
        [else (loop (+ i 1) acc)])))
  (unless (= (length raw-boards) expected-count)
    (error 'parse-deepcubea-stp-pickle-bytes
           "Expected ~a ~ax~a boards in pickle payload, found ~a"
           expected-count size size (length raw-boards)))
  (for/list ([b (in-list raw-boards)])
    (deepcubea-stp-tile-isomorphism b #:size size)))

;; Verifies the exact SHA-256 of the pinned DeepCubeA test pickle for `size`
;; (4, 5, 6, or 7) and returns all converted NxN STP boards.
(define (extract-deepcubea-stp-boards bts #:! size)
  (define spec (deepcubea-stp-spec-ref size))
  (define actual-sha256 (bytes->hex-string (sha256-bytes bts)))
  (unless (equal? actual-sha256 (deepcubea-stp-spec-sha256 spec))
    (error 'extract-deepcubea-stp-boards
           "SHA-256 mismatch for DeepCubeA ~a (~ax~a) test pickle: expected ~a, got ~a"
           (deepcubea-stp-spec-name spec) size size
           (deepcubea-stp-spec-sha256 spec) actual-sha256))
  (parse-deepcubea-stp-pickle-bytes bts
                                    #:size size
                                    #:tile-bytes (deepcubea-stp-spec-tile-bytes spec)
                                    #:expected-count (deepcubea-stp-spec-n-total spec)))

(define (write-boards-atomically! boards dst)
  (make-directory* (path-only dst))
  (define tmp-file (make-temporary-file "rkttmp~a" #f (path-only dst)))
  (with-handlers ([exn:fail? (λ (e)
                               (when (file-exists? tmp-file)
                                 (delete-file tmp-file))
                               (raise e))])
    (call-with-output-file tmp-file
      #:exists 'truncate/replace
      (λ (out)
        (displayln "(" out)
        (for ([b (in-list boards)])
          (display " " out)
          (write b out)
          (newline out))
        (displayln ")" out)))
    (rename-file-or-directory tmp-file dst #t)))

;; Ensures `<dst-dir>/stp<N>x<N>-deepcubea-test-<count>.rktd` exists locally.
;; `n-problems` is either `'all` or an exact positive integer <= the dataset size
;; (500 for 4x4/6x6/7x7; 496 for 5x5).
;; On cache miss, downloads the pinned DeepCubeA test pickle from GitHub,
;; verifies its SHA-256, converts all boards, and atomically writes the first
;; `count` boards.
(define (ensure-deepcubea-stp-test-file dst-dir #:! size #:! n-problems)
  (define spec (deepcubea-stp-spec-ref size))
  (define n-total (deepcubea-stp-spec-n-total spec))
  (define count
    (cond
      [(eq? n-problems 'all) n-total]
      [(and (exact-positive-integer? n-problems) (<= n-problems n-total)) n-problems]
      [else
       (error 'ensure-deepcubea-stp-test-file
              "DeepCubeA ~a (~ax~a) has ~a test problems; requested ~v"
              (deepcubea-stp-spec-name spec) size size n-total n-problems)]))
  (define dst
    (build-path dst-dir (format "stp~ax~a-deepcubea-test-~a.rktd" size size count)))
  (unless (file-exists? dst)
    (make-directory* dst-dir)
    (define tmp-pkl (make-temporary-file (format "deepcubea-~a-~~a.pkl" (deepcubea-stp-spec-name spec))
                                         #f dst-dir))
    (define boards
      (dynamic-wind
        void
        (λ ()
          (download-url-to-file! ((current-deepcubea-stp-test-url-fn) size) tmp-pkl)
          (extract-deepcubea-stp-boards (file->bytes tmp-pkl) #:size size))
        (λ ()
          (when (file-exists? tmp-pkl)
            (delete-file tmp-pkl)))))
    (write-boards-atomically! (take boards count) dst))
  dst)

(module+ test
  (require rackunit
           racket/tcp
           "../../from-lts-cm/misc.rkt")

  ;; Solved state & 1-move isomorphism across all 4 supported sizes (4, 5, 6, 7).
  (for ([sz (in-list '(4 5 6 7))])
    (define n2 (* sz sz))
    (define dca-goal (append (range 1 n2) '(0)))
    (check-equal? (deepcubea-stp-tile-isomorphism dca-goal #:size sz)
                  (range n2))
    (define dca-1move (append (range 1 (- n2 1)) (list 0 (- n2 1))))
    (check-equal? (deepcubea-stp-tile-isomorphism dca-1move #:size sz)
                  (list* 1 0 (range 2 n2)))
    ;; Odd-parity board raises an error.
    (define dca-unsolvable (list* 2 1 (append (range 3 n2) '(0))))
    (check-exn exn:fail? (λ () (deepcubea-stp-tile-isomorphism dca-unsolvable #:size sz))))

  ;; Wrong length / non-permutation / unsupported size raise errors.
  (check-exn exn:fail? (λ () (deepcubea-stp-tile-isomorphism (range 25) #:size 6)))
  (check-exn exn:fail? (λ () (deepcubea-stp-tile-isomorphism (make-list 36 0) #:size 6)))
  (check-exn exn:fail? (λ () (deepcubea-stp-spec-ref 3)))
  (check-exn exn:fail? (λ () (deepcubea-stp-spec-ref 8)))

  ;; Synthetic pickle parsing for uint8 (6x6, including tile 10 = 0x0a) and int64 (4x4).
  (define (wrap-uint8-board tiles)
    (bytes-append #"\x89C" (bytes (length tiles)) (list->bytes tiles) #"\x94t"))
  (define (wrap-int64-board tiles)
    (define payload
      (apply bytes-append
             (for/list ([t (in-list tiles)])
               (integer->integer-bytes t 8 #t #f))))
    (bytes-append #"\x89C" (bytes (bytes-length payload)) payload #"\x94t"))

  (define dca6-goal (append (range 1 36) '(0)))
  (define dca6-1move (append (range 1 35) '(0 35)))
  (define synthetic-pkl6
    (bytes-append #"hdr" (wrap-uint8-board dca6-goal) #"mid" (wrap-uint8-board dca6-1move) #"tl"))
  (check-equal? (parse-deepcubea-stp-pickle-bytes synthetic-pkl6 #:size 6 #:tile-bytes 1 #:expected-count 2)
                (list (range 36) (list* 1 0 (range 2 36))))
  (check-exn exn:fail?
             (λ () (parse-deepcubea-stp-pickle-bytes synthetic-pkl6 #:size 6 #:tile-bytes 1 #:expected-count 3)))

  (define dca4-goal (append (range 1 16) '(0)))
  (define synthetic-pkl4 (bytes-append #"hdr" (wrap-int64-board dca4-goal) #"tl"))
  (check-equal? (parse-deepcubea-stp-pickle-bytes synthetic-pkl4 #:size 4 #:tile-bytes 8 #:expected-count 1)
                (list (range 16)))

  ;; SHA-256 mismatch and invalid n-problems raise errors.
  (check-exn #rx"SHA-256 mismatch"
             (λ () (extract-deepcubea-stp-boards synthetic-pkl6 #:size 6)))
  (check-exn exn:fail?
             (λ () (ensure-deepcubea-stp-test-file "/tmp" #:size 6 #:n-problems 0)))
  (check-exn exn:fail?
             (λ () (ensure-deepcubea-stp-test-file "/tmp" #:size 5 #:n-problems 500)))
  (check-exn exn:fail?
             (λ () (ensure-deepcubea-stp-test-file "/tmp" #:size 6 #:n-problems 501)))

  ;; Cache hit returns immediately without touching the network, and bad SHA-256
  ;; download fails cleanly without leaving files behind.
  (define (serve-once status-line body)
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_lh port _rh _rp) (tcp-addresses listener #t))
    (thread
     (λ ()
       (define-values (in out) (tcp-accept listener))
       (let loop ()
         (define l (read-line in 'any))
         (unless (or (eof-object? l) (equal? l "")) (loop)))
       (fprintf out "~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n"
                status-line (bytes-length body))
       (write-bytes body out)
       (flush-output out)
       (close-input-port in)
       (close-output-port out)
       (tcp-close listener)))
    (format "http://127.0.0.1:~a/data_0.pkl" port))

  (define tmp-dir (make-temporary-directory "root-lts-dca-test-~a"))
  (dynamic-wind
    void
    (λ ()
      ;; Cache hit for 5x5 `'all` resolves to `stp5x5-deepcubea-test-496.rktd` without network.
      (define cached-5x5 (build-path tmp-dir "stp5x5-deepcubea-test-496.rktd"))
      (write-boards-atomically! (list (range 25)) cached-5x5)
      (parameterize ([current-deepcubea-stp-test-url-fn (λ (_) "http://127.0.0.1:1/unreachable.pkl")])
        (check-equal? (ensure-deepcubea-stp-test-file tmp-dir #:size 5 #:n-problems 'all)
                      cached-5x5))

      ;; Cache miss with wrong SHA-256 raises error and leaves no stray files.
      (define bad-url (serve-once "HTTP/1.1 200 OK" synthetic-pkl6))
      (parameterize ([current-deepcubea-stp-test-url-fn (λ (_) bad-url)])
        (check-exn #rx"SHA-256 mismatch"
                   (λ () (silent (ensure-deepcubea-stp-test-file tmp-dir #:size 7 #:n-problems 200)))))
      (check-false (file-exists? (build-path tmp-dir "stp7x7-deepcubea-test-200.rktd")))
      (check-equal? (map path->string (directory-list tmp-dir))
                    '("stp5x5-deepcubea-test-496.rktd")))
    (λ ()
      (delete-directory/files tmp-dir #:must-exist? #f))))
