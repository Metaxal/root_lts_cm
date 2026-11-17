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

;; Resolves a local domain file (or a self-contained domain directory containing `main.rkt`),
;; checking `path-str` directly first and then relative to `root-lts-dir` if `path-str` is relative.
(define (resolve-domain-file path-str)
  (define (file-or-dir-main p)
    (cond
      [(file-exists? p) (simple-form-path p)]
      [(and (directory-exists? p) (file-exists? (build-path p "main.rkt")))
       (simple-form-path (build-path p "main.rkt"))]
      [else #f]))
  (cond
    [(not path-str) #f]
    [(not (path-string? path-str))
     (raise-argument-error 'resolve-domain-file "(or/c #f path-string?)" path-str)]
    [else
     (or (file-or-dir-main path-str)
         (and (relative-path? path-str)
              (file-or-dir-main (build-path root-lts-dir path-str)))
         (error 'resolve-domain-file
                (string-append
                 "Domain file not found: ~v\n"
                 "If this log file was recorded on another machine or checkout, convert its paths with:\n"
                 "  racket -l- root-lts/relocate-log --in-place <log.rktd>")
                path-str))]))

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
     (unless resolved
       (error 'dynamic-require-domain "Domain file not found: ~v" domain-mod))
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
  (check-false (resolve-domain-file #f))
  (check-exn exn:fail:contract? (λ () (resolve-domain-file "")))
  (check-exn exn:fail:contract? (λ () (resolve-domain-file 123)))
  (check-pred domain? (dynamic-require-domain "domains/sokoban/sokoban.rkt"))
  (check-pred domain? (dynamic-require-domain "domains/sokoban/main.rkt"))
  (check-pred domain? (dynamic-require-domain "domains/sokoban"))
  (check-pred domain? (dynamic-require-domain 'root-lts/domains/sokoban/main))
  (check-pred domain? (dynamic-require-domain (domain/kw #:state? s? #:n-actions 2 #:transition trans #:solved? sol?)))
  ;; Explicit existing paths in another worktree must NOT be hijacked to `root-lts-dir`:
  (let ([tmp (make-temporary-directory "domain-worktree-test-~a")])
    (dynamic-wind
      void
      (λ ()
        (define other-dom-dir (build-path tmp "root-lts" "domains" "sokoban"))
        (make-directory* other-dom-dir)
        (define other-main (build-path other-dom-dir "main.rkt"))
        (display-to-file "#lang racket/base\n" other-main #:exists 'replace)
        (check-equal? (resolve-domain-file other-dom-dir) (simple-form-path other-main))
        (check-equal? (resolve-domain-file other-main) (simple-form-path other-main)))
      (λ ()
        (delete-directory/files tmp #:must-exist? #f))))
  ;; Nonexistent or un-relocated foreign paths must fail fast:
  (check-exn exn:fail? (λ () (dynamic-require-domain "")))
  (check-exn exn:fail? (λ () (dynamic-require-domain #f)))
  (check-exn exn:fail? (λ () (resolve-domain-file "nonexistent-domain-file.rkt")))
  (check-exn exn:fail? (λ () (resolve-domain-file "/other/machine/root-lts/domains/sokoban")))
  (check-exn exn:fail? (λ () (resolve-domain-file "/nonexistent/abs/path/domain.rkt")))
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
