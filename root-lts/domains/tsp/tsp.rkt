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

(require racket/string
         racket/list
         racket/match
         (except-in "../../from-lts-cm/byte-board.rkt" drows dcols)
         (only-in "../../from-lts-cm/misc.rkt" ++ cons!)
         assert2
         text-block
         "../../misc.rkt"
         "../../domain.rkt"
         (only-in "../../root-lts.rkt" node-act)
         define2/struct2
         define2)

(provide (all-defined-out)
         (rename-out [domain:tsp the-domain]))

;***************************************************************************************;
;****                          Travelling Salesman Problem                          ****;
;***************************************************************************************;

;;; Grid TSP domain from:
;;;   https://icml.cc/virtual/2025/poster/45623
;;;   https://github.com/tuero/tsp_cpp

;=================;
;=== Constants ===;
;=================;

(define cell-empty 0)
(define cell-agent 1)
(define cell-wall 2)
(define cell-city-unvisited 3)
(define cell-city-visited 4)
(define cell-start-city 5)
(define cell-agent-at-city 6)
(define cell-agent-at-start-city 7)
(define cell-last 7) ; max element

;; Map for converting element codes to display strings
(define chars " @#.!S&$")

(define n-actions 4) ; 0=up 1=left 2=down 3=right

;=======================;
;=== Data Structures ===;
;=======================;

;; The SHARED part of the tsp state. One instance of this is created per problem.
;; Start city is whichever city the agent visits first (which could be the one the agent is at
;; in the initial state).
(struct2 tsp-shared (board         ; byte-board: (board?) Contains ONLY walls and cell-empty
                     city-rows     ; bytes?: Row index for each city
                     city-cols     ; bytes?: Column index for each city
                     n-cities)     ; fixnum: Total number of cities
         #:transparent)

;; Node-Specific State (The 'state' field in the tsp struct)
;; A compact `bytes` object with the following layout:
;; [0]: Agent row
;; [1]: Agent column
;; [2]; Start city (255 if none yet)
;; [3]: Count of cities remaining to be visited
;; [4...N]: Bitmask of visited cities (8 cities per byte)

;; The "full state" passed to functions like do-action.
(struct2 tsp (base  ; tsp-shared? - The shared struct instance
              state) ; bytes? - The node-specific bytes
  #:transparent)

;===========================;
;=== Accessors & Helpers ===;
;===========================;

;; get-visited-key gets the hashable, node-specific part of the state
(define (get-visited-key a-tsp)
  (tsp-state a-tsp))

(define (tsp-solution? a-tsp)
  (match-define (tsp (tsp-shared brd city-rows city-cols n-cities) state)
    a-tsp)
  (define start-city (tsp-state-start-city state))
  (and start-city
       (= 0 (tsp-state-remaining state))
       ;; Returned to the start city
       (= (tsp-state-agent-row state)
          (bytes-ref city-rows start-city))
       (= (tsp-state-agent-col state)
          (bytes-ref city-cols start-city))))

(define (tsp-copy a-tsp)
  (tsp (tsp-base a-tsp)
       (bytes-copy (tsp-state a-tsp))))

;===================================================================;
;=== Node-State Accessors (operating on the node-specific bytes) ===;
;===================================================================;

(define (tsp-state-agent-row state)
  (bytes-ref state 0))

(define (tsp-state-agent-col state)
  (bytes-ref state 1))

(define (set-tsp-state-agent! state row col)
  (bytes-set! state 0 row)
  (bytes-set! state 1 col))

(define (tsp-state-start-city state)
  (define b (bytes-ref state 2))
  (and (not (= b 255))
       b))

(define (set-tsp-state-start-city! a-tsp city)
  (bytes-set! a-tsp 2 city))

(define (tsp-state-remaining state)
  (bytes-ref state 3))

(define (set-tsp-state-remaining! state n)
  (bytes-set! state 3 n))

(define (city-visited? state city-idx)
  (define byte-idx (+ 4 (arithmetic-shift city-idx -3)))  ; city-idx / 8
  (define B (bytes-ref state byte-idx))
  (define bit-mask (arithmetic-shift 1 (bitwise-and city-idx 7))) ; 1 << (city-idx % 8)
  (not (zero? (bitwise-and B bit-mask))))

(define (set-city-visited! state city-idx)
  (define byte-idx (+ 4 (arithmetic-shift city-idx -3)))  ; city-idx / 8
  (define old-byte (bytes-ref state byte-idx))
  (define bit-mask (arithmetic-shift 1 (bitwise-and city-idx 7))) ; 1 << (city-idx % 8)
  (define new-byte (bitwise-ior old-byte bit-mask))
  (bytes-set! state byte-idx new-byte)
  (unless (tsp-state-start-city state)
    (set-tsp-state-start-city! state city-idx))
  (unless (= old-byte new-byte) ; already visited?
    (set-tsp-state-remaining! state (- (tsp-state-remaining state) 1))))

(define (make-tsp-state #:! agent-row #:! agent-col #:! n-cities #:! start-city)
  (define state (make-bytes (+ 4 (quotient (+ n-cities 7) 8)) 0))
  (bytes-set! state 2 (or start-city 255))

  (set-tsp-state-remaining! state (- n-cities (if start-city 1 0)))
  (set-tsp-state-agent! state agent-row agent-col)
  state)

;===============================;
;=== State Application Macro ===;
;===============================;

;; Temporarily mutates the board to reflect the state of the game.
;; If internal? is #true, the board contains information about which city is where, so as to
;; update the state efficiently. Use #:internal? #false for the agent's view.
;; NOTICE: This is *not* concurrency-friendly.
(define (with-tsp-state/proc a-tsp proc #:? [internal? #false])
  (match-define (tsp (tsp-shared brd city-rows city-cols n-cities) state)
    a-tsp)
  (define orig-agent-row (tsp-state-agent-row state))
  (define orig-agent-col (tsp-state-agent-col state))
  (define start-city (or (tsp-state-start-city state) 255))

  ;; Place cities on the board
  (for ([city (in-range n-cities)])
    (board-set! brd
                (bytes-ref city-rows city)
                (bytes-ref city-cols city)
                (cond
                  [(= city start-city)        cell-start-city]
                  [(city-visited? state city) cell-city-visited]
                  [else                       (if internal?
                                                  (+ cell-last 1 city) ; so we can read the index directly in `move!`
                                                  cell-city-unvisited)])))

  ;; Place agent (overwrites city if they share a cell)
  (define cell-at-agent (board-ref brd orig-agent-row orig-agent-col))
  (board-set! brd
              orig-agent-row
              orig-agent-col
              (cond
                [(= cell-at-agent cell-start-city)     cell-agent-at-start-city]
                [(= cell-at-agent cell-city-visited)   cell-agent-at-city]
                [(= cell-at-agent cell-city-unvisited) cell-agent-at-city]
                [else                                  cell-agent]))

  ;; Execute body and ensure cleanup
  (begin0
    (proc)

    ;; Cleanup: Restore agent and city cells
    (board-set! brd orig-agent-row orig-agent-col cell-empty)
    (for ([i (in-range n-cities)])
      (board-set! brd
                  (bytes-ref city-rows i)
                  (bytes-ref city-cols i)
                  cell-empty))))

(define-syntax-rule (with-tsp-state a-tsp body ...)
  (with-tsp-state/proc a-tsp (λ () body ...)))

;=================;
;=== Do action ===;
;=================;

(define drows (vector -1 0 1 0)) ; up, left, down, right
(define dcols (vector 0 -1 0 1))

(define (move! a-tsp act)
  (match-define (tsp (tsp-shared brd city-rows city-cols n-cities) state)
    a-tsp)
  (with-tsp-state/proc a-tsp
    #:internal? #true
    (λ ()
      (define row0 (tsp-state-agent-row state))
      (define col0 (tsp-state-agent-col state))
      (define drow (vector-ref drows act))
      (define dcol (vector-ref dcols act))
      (define row2 (+ row0 drow))
      (define col2 (+ col0 dcol))
      (when (board-in-bounds? brd row2 col2)
        (define cell2 (board-ref brd row2 col2))
        (unless (= cell-wall cell2)
          (set-tsp-state-agent! state row2 col2))
        (when (> cell2 cell-last) ; unvisited city
          (define city (- cell2 cell-last 1))
          (set-city-visited! state city))))))

(define (do-action a-tsp act)
  (define tsp2 (tsp-copy a-tsp))
  (move! tsp2 act)
  tsp2)

;=========================;
;=== Parsing & Display ===;
;=========================;

;; Parses a problem description and returns a `tsp`.
;; Assumes that no other city besides an initial city at the agent's start position has been visited.
(define (problem-string->tsp str)
  (define tokens (string-split str "|"))
  (unless (>= (length tokens) 2)
    (error 'problem-string->tsp "Invalid TSP problem string (fewer than 2 header tokens): ~v" str))
  (define n-rows (string->number (first tokens)))
  (define n-cols (string->number (second tokens)))
  (unless (and (exact-positive-integer? n-rows) (exact-positive-integer? n-cols))
    (error 'problem-string->tsp "Invalid board dimensions (~v x ~v) in TSP problem string" n-rows n-cols))
  (define cell-tokens (drop tokens 2))
  (unless (= (length cell-tokens) (* n-rows n-cols))
    (error 'problem-string->tsp
           "Expected ~a cell tokens for ~ax~a board, got ~a"
           (* n-rows n-cols) n-rows n-cols (length cell-tokens)))
  (define brd (make-board n-rows n-cols cell-empty))
  (define city-row-list '())
  (define city-col-list '())
  (define agent-row #f)
  (define agent-col #f)
  (define city-idx 0)
  (define start-city #f)

  (for ([tok (in-list cell-tokens)]
        [i (in-naturals)])
    (define-values (row col) (quotient/remainder i n-cols))
    (define val (string->number tok))
    (unless (exact-integer? val)
      (error 'problem-string->tsp "Non-integer cell token ~v at index ~a" tok i))
    (cond
      [(= val cell-empty) (void)]
      [(= val cell-wall)
       (board-set! brd row col cell-wall)]
      [(= val cell-agent)
       (assert (not agent-row)) ; only one location for the agent
       (set! agent-row row)
       (set! agent-col col)]
      [(or (= val cell-city-unvisited)
           (= val cell-start-city))
       (cons! city-row-list row)
       (cons! city-col-list col)
       (++ city-idx)]
      [(or (= val cell-agent-at-city)
           (= val cell-agent-at-start-city))
       (assert (not agent-row)) ; only one location for the agent
       (set! agent-row row)
       (set! agent-col col)
       (set! start-city city-idx)
       (cons! city-row-list row)
       (cons! city-col-list col)
       (++ city-idx)]
      [(= val cell-city-visited)
       (error 'problem-string->tsp "Not implemented: cell-city-visited")]
      [else
       (error 'problem-string->tsp "Unknown cell code ~v (token ~v) at index ~a" val tok i)]))

  (unless agent-row
    (error 'problem-string->tsp "No agent found in problem string"))

  (define n-cities (length city-row-list))
  (define city-rows (list->bytes (reverse city-row-list))) ; Reverse so index 0 is first city
  (define city-cols (list->bytes (reverse city-col-list)))
  ;; Shared part of the state
  (define base (tsp-shared/kw #:board brd #:city-rows city-rows #:city-cols city-cols #:n-cities n-cities))
  ;; Non-shared part of the state
  (define state (make-tsp-state #:agent-row agent-row #:agent-col agent-col #:n-cities n-cities #:start-city start-city))

  (tsp/kw #:base base #:state state))


(define (tsp->serial a-tsp)
  (struct->vector a-tsp))

(define (serial->tsp serial)
  (match serial
    [(? string?)
     (problem-string->tsp serial)]
    [(vector 'struct:tsp args ...)
     (apply tsp args)]))

;; NOTICE: NOT the converse of problem-string->tsp
(define (tsp->string a-tsp)
  (with-tsp-state a-tsp
    (define brd (tsp-shared-board (tsp-base a-tsp)))
    (tblock->string
     (frame
      (string-join
       (for/list ([r (in-range (board-n-rows brd))])
         (apply
          string
          (for/list ([c (in-range (board-n-cols brd))])
            (string-ref chars (board-ref brd r c)))))
        "\n")))))

;=====================;
;=== Context Model ===;
;=====================;

(define (collect-contexts a-tsp nd collect-context!)
  (with-tsp-state a-tsp
    (match-define (tsp (tsp-shared brd city-rows city-cols n-cities) state)
      a-tsp)
    (board-relative-tiling/collect* brd
                                    #:collect! collect-context!
                                    #:row-dist 3 #:col-dist 3
                                    #:row-span 3 #:col-span 3
                                    #:row (tsp-state-agent-row state) #:col (tsp-state-agent-col state)
                                    #:max-value cell-last #:pad-value cell-wall)
    (collect-context!
     ;; No encoding necessary since there's only one number
     (or (node-act nd) n-actions))))


(module+ drracket
  (require "../../context-model.rkt"
           "../../from-lts-cm/misc.rkt")
  (let ()
    (define problem-str
      "10|10|02|00|03|00|00|00|00|00|00|02|00|02|00|00|00|00|03|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|02|00|01|00|00|00|00|00|00|00|00|03|00|00|00|00|00|00|00|00|00|03|00|00|00|00|00|02|03|03|02|03|00|00|00|03|00|00|03|00|00|00|00|03|03|02|00|00|00|00|00|00|02|00|02|00|00|00|00|00|03|00|00|02")
    (define tsp1 (problem-string->tsp problem-str))
    (print-n-mutex-sets-table
     #:collect-contexts-dict (ids->assoc collect-contexts)
     #:domain-state tsp1)))

;==============;
;=== Domain ===;
;==============;

(define domain:tsp
  (domain/kw #:state? tsp?
               #:n-actions n-actions
               #:transition do-action
               #:solved? tsp-solution?
               #:state->string tsp->string
               #:serialize tsp->serial
               #:deserialize serial->tsp
               #:get-visited-key get-visited-key
               #:file-prefix "tsp"))

;================;
;=== Datasets ===;
;================;

;; n-cities: number of UNvisited cities (excluding the agent's position)
(define (generate-serial-problem n-cities)
    (define template
    "10|10|02|00|00|00|00|00|00|00|00|02|00|02|00|00|00|00|00|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|00|00|00|00|02|00|02|00|00|00|00|00|00|00|00|02")
    (define tokens (apply vector (string-split template "|")))
    (define len (vector-length tokens))
    (define (place! tok)
      (let loop ()
        (define pos (random len))
        (cond [(string=? "00" (vector-ref tokens pos))
               (vector-set! tokens pos tok)]
              [else (loop)])))
    ;; Place cities
    (for ([i (in-range n-cities)])
      (place! "03"))
    ; Place agent
    (place! "01")
    (string-join (vector->list tokens) "|"))

;============;
;=== Test ===;
;============;

(module+ test
  (require rackunit)

  (let ()
    (define problem-str
      "10|10|02|00|03|00|00|00|00|00|00|02|00|02|00|00|00|00|03|00|02|00|00|00|00|00|00|00|00|00|00|00|00|00|00|02|00|00|02|00|01|00|00|00|00|00|00|00|00|03|00|00|00|00|00|00|00|00|00|03|00|00|00|00|00|02|03|03|02|03|00|00|00|03|00|00|03|00|00|00|00|03|03|02|00|00|00|00|00|00|02|00|02|00|00|00|00|00|03|00|00|02")

    (define tsp0 (problem-string->tsp problem-str))

    (define-values (up left down right) (values 0 1 2 3))
    (define last-tsp
      (for/fold ([a-tsp tsp0])
                ([act (in-list (list down left down down right right right down left left left down down left up up up left down left left left left down
                                     up up up up up up right right up up right right right right down down right down down))])
        (do-action a-tsp act)))
    (check-true (tsp-solution? last-tsp)))

  (let ()
    (define pb (generate-serial-problem 10))
    (define t (problem-string->tsp pb))
    (check-equal? t (serial->tsp (tsp->serial t)))))

