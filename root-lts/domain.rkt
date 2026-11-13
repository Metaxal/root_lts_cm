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

(require racket/path
         racket/file
         racket/runtime-path
         assert2
         "misc.rkt"
         define2/struct2
         define2)

(provide (struct-out domain)
         domain/kw
         domain-transition*
         domain-scramble
         domain-write-problems-to-file
         domain-generate-random-problems
         domain-generate-random-problems-file
         root-lts-dir
         root-lts-relocated-candidates
         resolve-domain-file
         dynamic-require-domain)


;; state?          : any/c -> any/c
;; n-actions       : (or #f integer?) ; An action is a nonnegative exact integer. `#f` means unknown
;; transition      : state? action -> state?
;; solved?         : state? -> any/c
;; make-solved-state :  -> state? ; Not all domains can implement this.
;; state->string   : state? -> string?
;; serialize       : state? -> any/c ; a value that can be `fasl`ed
;; deserialize     : any/c -> state?
;; get-visited-key : (or #f (state? -> any/c)) ; ideally returns a hashable value. Used for transposition tables
;;                   (i.e., pruning on state equivalence)
;;                   The special return value #f means that the state should not be included in the hash
;;                   and thus cannot be pruned.
;; file-prefix     : (or/c #f path-string?)
;;
;; A domain (such as sokoban) must implement these functions
(struct2 domain (state?
                 n-actions
                 transition
                 solved?
                 [state->string #f]
                 [make-solved-state #f]
                 [serialize values]
                 [deserialize values]
                 [get-visited-key #f]
                 [file-prefix #f])
         #:fender
         (begin
           (assert (procedure-arity-includes? state? 1) state?)
           (assert (or (not n-actions) (exact-nonnegative-integer? n-actions)) n-actions)
           (assert (procedure-arity-includes? transition 2) transition)
           (assert (procedure-arity-includes? solved? 1) solved?)
           (assert (or (not make-solved-state) (procedure-arity-includes? make-solved-state 0)) make-solved-state)
           (assert (procedure-arity-includes? serialize 1) serialize)
           (assert (procedure-arity-includes? deserialize 1) deserialize)
           (assert (or (not get-visited-key) (procedure-arity-includes? get-visited-key 1)) get-visited-key)
           (assert (or (not state->string) (procedure-arity-includes? state->string 1)) state->string)
           (assert (or (not file-prefix) (path-string? file-prefix)) file-prefix))
         #:transparent)

(define-runtime-path root-lts-dir ".")

(define root-lts-elem (string->path "root-lts"))

;; Yields relocated candidate paths under `root-lts-dir` for every `"root-lts"`
;; directory component in `p` (ordered from innermost `"root-lts"` to outermost),
;; using `explode-path` so repeated slashes, trailing slashes, and nested clones
;; (e.g. `/home/alice/root-lts/root-lts/domains/sokoban`) are handled cleanly.
(define (root-lts-relocated-candidates p)
  (let loop ([parts (explode-path p)]
             [acc '()])
    (cond
      [(or (null? parts) (null? (cdr parts))) acc]
      [(equal? (car parts) root-lts-elem)
       (loop (cdr parts) (cons (apply build-path root-lts-dir (cdr parts)) acc))]
      [else
       (loop (cdr parts) acc)])))

;; Resolves a domain file (or a self-contained domain directory containing `main.rkt`) that might
;; have been recorded on a different machine, repository clone/worktree, or relative path.
(define (resolve-domain-file path-str)
  (define (file-or-dir-main p)
    (cond
      [(not (path-string? p)) #f]
      [(file-exists? p) (simple-form-path p)]
      [(and (directory-exists? p) (file-exists? (build-path p "main.rkt")))
       (simple-form-path (build-path p "main.rkt"))]
      [else #f]))
  (cond
    [(not path-str) #f]
    [(not (path-string? path-str)) path-str]
    [else
     (or (for/or ([cand (in-list (root-lts-relocated-candidates path-str))])
           (file-or-dir-main cand))
         (and (relative-path? path-str)
              (file-or-dir-main (build-path root-lts-dir path-str)))
         (file-or-dir-main path-str)
         path-str)]))

;; Dynamically requires `sym` (default 'the-domain) from `domain-mod`.
;; `domain-mod` can be:
;; - an existing `domain?` struct (returned as-is)
;; - a module path symbol? (e.g. 'root-lts/domains/sokoban/sokoban)
;; - a path-string? to a domain file (resolved via `resolve-domain-file`)
(define (dynamic-require-domain domain-mod [sym 'the-domain])
  (cond
    [(domain? domain-mod) domain-mod]
    [(symbol? domain-mod)
     (define dom (dynamic-require domain-mod sym))
     (assert (domain? dom) dom)
     dom]
    [else
     (define resolved (resolve-domain-file domain-mod))
     (unless (and resolved (path-string? resolved) (file-exists? resolved))
       (error 'dynamic-require-domain "Domain file not found: ~v (resolved: ~v)" domain-mod resolved))
     (define dom (dynamic-require (path->complete-path resolved) sym))
     (assert (domain? dom) dom)
     dom]))

(module+ test
  (require rackunit)
  (define s? (λ (s) #t))
  (define trans (λ (s a) s))
  (define sol? (λ (s) #f))
  (check-equal?
   (domain/kw #:solved? sol? #:n-actions 3 #:state? s? #:transition trans)
   (domain #;state?: s?
           #;n-actions: 3
           #;transition: trans
           #;solved?: sol?
           #;state->string: #f
           #;make-solved-state: #f
           #;serialize values
           #;deserialize values
           #;get-visited-key: #f
           #;file-prefix #f))

  ;; Fender validation checks
  (check-exn exn:fail? (λ () (domain/kw #:state? 'not-a-proc #:n-actions 3 #:transition trans #:solved? sol?)))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions -1 #:transition trans #:solved? sol?)))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions 3 #:transition (λ (s) s) #:solved? sol?)))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions 3 #:transition trans #:solved? (λ () #t))))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions 3 #:transition trans #:solved? sol? #:make-solved-state (λ (x) x))))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions 3 #:transition trans #:solved? sol? #:serialize 'not-a-proc)))
  (check-exn exn:fail? (λ () (domain/kw #:state? s? #:n-actions 3 #:transition trans #:solved? sol? #:file-prefix 123)))

  ;; Dynamic require & resolution checks
  (check-pred domain? (dynamic-require-domain "domains/sokoban/sokoban.rkt"))
  (check-pred domain? (dynamic-require-domain "domains/sokoban/main.rkt"))
  (check-pred domain? (dynamic-require-domain "domains/sokoban"))
  (check-pred domain? (dynamic-require-domain 'root-lts/domains/sokoban/main))
  (check-pred domain? (dynamic-require-domain (domain/kw #:state? s? #:n-actions 2 #:transition trans #:solved? sol?)))
  (check-pred domain? (dynamic-require-domain "/other/machine/root-lts/domains/sokoban"))
  (check-pred domain? (dynamic-require-domain "/other/machine/root-lts//domains/sokoban/"))
  (check-pred domain? (dynamic-require-domain "/home/alice/root-lts/root-lts/domains/sokoban/main.rkt"))
  (check-equal? (resolve-domain-file "/other/machine/root-lts/") "/other/machine/root-lts/")
  (check-exn exn:fail? (λ () (dynamic-require-domain "")))
  (check-exn exn:fail? (λ () (dynamic-require-domain "nonexistent-domain-file.rkt")))
  (check-equal? (resolve-domain-file "/nonexistent/abs/path/domain.rkt") "/nonexistent/abs/path/domain.rkt")
  (check-exn exn:fail? (λ () (dynamic-require-domain "/nonexistent/abs/path/domain.rkt"))))

;==========================================;
;=== Helpers for domain implementations ===;
;==========================================;

(define ((domain-transition* dom) state actions)
  (define transition (domain-transition dom))
  (for/fold ([state state])
            ([act actions]) ; list of vector or...
    (transition state act)))

;; For reversible domains only
(define (domain-scramble dom state n)
  (define n-actions (domain-n-actions dom))
  (define transition (domain-transition dom))
  (for/fold ([state state])
            ([i (in-range n)])
    (transition state (random n-actions))))

(define (domain-write-problems-to-file dom
                                       #:! get-problems ; thunk; not serialized problems
                                       #:file fpath
                                       #:? [exists 'skip])
  (define serialize (domain-serialize dom))
  (write-thunk-to-file (λ () (map serialize (get-problems))) fpath #:exists exists)
  fpath)

;; Only for reversible domains (Rubik's Cube, Sliding Tile Puzzle, Lights Out, ...)
;; but not for Sokoban, The Witness, Mastermind, TSP, etc.
(define (domain-generate-random-problems dom
                                         #:! make-solved-state
                                         #:! n-problems
                                         #:! walk-min #:! walk-max)
  (for/list ([i n-problems])
    (define len (random walk-min (+ 1 walk-max)))
    (domain-scramble dom (make-solved-state) len)))

;; For reversible domains only
(define (domain-generate-random-problems-file dom
                                              #:? [dir "data"]
                                              #:? [make-solved-state (domain-make-solved-state dom)])
  (define file-prefix (domain-file-prefix dom))
  (assert (procedure-arity-includes? make-solved-state 0))
  (assert (path-string? file-prefix))
  (λ (#:! n-problems #:! walk-min #:! walk-max #:? [exists 'skip])

    (define (get-problems)
      (domain-generate-random-problems dom
                                       #:make-solved-state make-solved-state
                                       #:n-problems n-problems
                                       #:walk-min walk-min #:walk-max walk-max))
    (define name (format "~a-~a-walk~a-~a.rktd" file-prefix n-problems walk-min walk-max))
    (define fpath (build-path dir name))
    (domain-write-problems-to-file dom #:get-problems get-problems #:file fpath #:exists exists)))
