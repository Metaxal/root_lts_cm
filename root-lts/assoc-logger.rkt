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

(require racket/file
         racket/dict
         "collector.rkt"
         "read-procedure.rkt"
         define2/struct2
         define2)

(provide assoc-logger/kw ; created by struct2
         (struct-out assoc-logger)
         current-assoc-logger
         assoc-log!
         assoc-log-assoc!
         flush-assoc-logger!
         log-assoc-time-ms!
         log-file->dlist
         dlist-info
         log-file-info)

;; Assoc ensures that the key order is preserved.
(struct2 assoc-logger ([collect (make-list-collector) #:mutable] [file #f]) #:transparent)

(define current-assoc-logger (make-parameter #f))

;; Nicely combined with ids->assoc
(define (assoc-log-assoc! assocs [logger (current-assoc-logger)])
  (when logger
    (define collect (assoc-logger-collect logger))
    ;; Using a set for checking key existence is more efficient than `memq` on a list.
    (define seen-keys (make-hasheq (collect)))
    (for ([(key val) (in-dict assocs)])
      (when (hash-has-key? seen-keys key)
        (error 'assoc-log-assoc! "key already exists: ~a value: ~a" key val))
      (hash-set! seen-keys key #t)
      (collect (cons key val)))))

(define (assoc-log! key val [logger (current-assoc-logger)])
  (assoc-log-assoc! (list (cons key val)) logger))

;; Write the contents of the collector to file, and empties
(define (flush-assoc-logger! [lg (current-assoc-logger)])
  (when lg
    (define f (assoc-logger-file lg))
    (define l ((assoc-logger-collect lg)))
    (cond
      [f
       (with-output-to-file f #:exists 'append
         (λ () (writeln l)))]
      [else
       (writeln l)])
    (set-assoc-logger-collect! lg (make-list-collector))))

(module+ test
  (require rackunit
           racket/port)
  (define lg (assoc-logger/kw))
  (assoc-log! 'name "helen" lg)
  (assoc-log! 'age 4 lg)
  (check-equal? (with-output-to-string (λ () (flush-assoc-logger! lg)))
                "((name . \"helen\") (age . 4))\n")
  (assoc-log! 'age 12 lg)
  (assoc-log! 'name "marco" lg)
  (check-equal? (with-output-to-string (λ () (flush-assoc-logger! lg)))
                "((age . 12) (name . \"marco\"))\n")

  ;; current-assoc-logger and file
  (define f (make-temporary-file))
  (parameterize ([current-assoc-logger (assoc-logger/kw #:file f)])
    (assoc-log! 'name "helen")
    (assoc-log! 'age 4)
    (flush-assoc-logger!)
    (assoc-log-assoc! '((age . 12) (name . "marco")))
    (flush-assoc-logger!))
  (define res (file->list f))
  (check-equal? res
                '(((name . "helen") (age . 4))
                  ((age . 12) (name . "marco"))))
  (check-equal? (log-file->dlist f) res)
  (delete-file f)

  ;; log-file-info with learned βw-depth update (and legacy wt-gamma compatibility)
  (define f2 (make-temporary-file))
  (parameterize ([current-assoc-logger (assoc-logger/kw #:file f2)])
    (assoc-log! 'state 'init)
    (assoc-log! 'info '((domain-file . "stp.rkt") (βw-depth . 0.5)))
    (flush-assoc-logger!)
    (assoc-log! 'state 'train)
    (assoc-log! 'βw-depth 0.25)
    (flush-assoc-logger!))
  (check-equal? (log-file-info f2)
                '((domain-file . "stp.rkt") (βw-depth . 0.25)))
  (delete-file f2)

  (define f3 (make-temporary-file))
  (parameterize ([current-assoc-logger (assoc-logger/kw #:file f3)])
    (assoc-log! 'state 'init)
    (assoc-log! 'info '((domain-file . "stp.rkt") (wt-gamma . 0.5)))
    (flush-assoc-logger!)
    (assoc-log! 'state 'train)
    (assoc-log! 'wt-gamma 0.35)
    (flush-assoc-logger!))
  (check-equal? (dict-ref (log-file-info f3) 'βw-depth) 0.35)
  (delete-file f3)
  )

(define (log-assoc-time-ms! key thunk #:logger [logger (current-assoc-logger)])
  (if logger
      (let ([start (current-milliseconds)])
        (begin0 (thunk)
                (assoc-log! key (- (current-milliseconds) start) logger)))
      (thunk)))

;; Reads an assoc-logger .rktd file into a list of assoc dictionaries.
(define (log-file->dlist f)
  (parameterize ([current-readtable readtable-#<procedure:>])
    (file->list f)))

;; Extracts the 'info dictionary from a parsed log dlist (updating 'βw-depth to the latest logged value if any).
(define (dlist-info dl)
  (unless (list? dl)
    (raise-argument-error 'dlist-info "list?" dl))
  (for ([entry (in-list dl)])
    (unless (dict? entry)
      (error 'dlist-info "Malformed non-dictionary entry in log dlist: ~v" entry)))
  (define init-entry
    (findf (λ (entry) (eq? (dict-ref entry 'state #f) 'init)) dl))
  (and init-entry
       (let ([base-info
              (dict-ref init-entry 'info
                        (λ ()
                          (error 'dlist-info
                                 "(state . init) entry is missing 'info dictionary: ~v"
                                 init-entry)))]
             [last-βw-depth
              (for/fold ([v #f]) ([entry (in-list dl)])
                (or (dict-ref entry 'βw-depth #f)
                    (dict-ref entry 'wt-gamma #f)
                    v))])
         (if last-βw-depth
             (dict-set base-info 'βw-depth last-βw-depth)
             base-info))))

;; Returns the info dictionary of a log file (updating 'βw-depth to the latest logged value if any).
(define (log-file-info f)
  (with-handlers ([exn:fail? (λ (e)
                               (eprintf "\nError when loading log file ~v\n" f)
                               (raise e))])
    (dlist-info (log-file->dlist f))))
