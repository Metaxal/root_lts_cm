#lang racket/gui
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

(require racket/runtime-path
         (only-in "../from-lts-cm/misc.rkt" path-string->string)
         "../xp-base.rkt"
         "../read-procedure.rkt"
         search-list-box
         define2)

;;; Navigate all the logs using filters

(provide make-log-navigator-frame)

(define-runtime-path log-analysis.rkt "../log-analysis.rkt")

(define (get-info f)
  (parameterize ([current-readtable readtable-#<procedure:>])
    (define v (file->value f))
    (define fstr (path-string->string f))
    (cond
      [(not (dict? v))
       (eprintf "Not a dict, skipping: ~v\n" fstr)
       '()]
      [(dict-ref v 'info #f)
       =>
       (λ (v) (cons (cons 'log-file fstr) v))]
      [else
       (eprintf "No info, skipping: ~v\n" fstr)
       '()])))

(define (infos->hash infos)
  (define h (make-hasheq))
  (for* ([info (in-list infos)]
         [(k v) (in-dict info)])
    (hash-update! h k
                  (λ (old) (if (member v old)
                               old
                               (cons v old)))
                  '()))
  h)

(define (make-log-navigator-frame #:? [log-dir log-dir] #:? [log-paths #f])

  (define files
    (cond
      [log-paths]
      [(and log-dir (directory-exists? log-dir))
       (directory-list log-dir #:build? #t)]
      [else '()]))

  (define orig-infos
    (filter-not
     empty?
     (for/list ([f (in-list files)]
                #:when (path-has-extension? f #".rktd"))
       (get-info f))))

  (define fr (new frame% [label "Log navigator"] [height 500]))
  (define bt-panel (new horizontal-panel% [parent fr] [stretchable-height #f]))
  (void (new button% [parent bt-panel] [label "Reset"]
             [callback (λ (bt ev) (fill-vp! orig-infos '()))]))
  (void (new button% [parent bt-panel] [label "Choose directory…"]
             [callback (λ (bt ev)
                         (define dir (get-directory "Choose a directory of log files"))
                         (when dir
                           (define fr2 (make-log-navigator-frame #:log-dir dir))
                           (send fr2 show #true)
                           (send fr show #false)
                           fr2))]))

  (define vp #f)

  (define no-value (string->uninterned-symbol "no-value"))

  (define (sort-keys keys)
    (sort keys
          string<?
          #:key (λ (s) (define str (~a s))
                  (if (char=? (string-ref str 0) #\*)
                      (substring str 1) ; remove leading * of globals
                      str))
          #:cache-keys? #t))

  (define (filter-infos infos filters)
    (filter (λ (info)
              (for/and ([(k str) (in-dict filters)])
                (equal? (~v (dict-ref info k no-value)) str)))
            infos))


  (define (fill-vp! infos filters)
    (define h (infos->hash infos))
    (send fr begin-container-sequence)
    (when vp (send fr delete-child vp))
    (set! vp (new vertical-panel% [parent fr]
                  [style '(auto-vscroll)]
                  [alignment '(left top)]))
    (new button% [parent vp] [label (format "Analyze ~a logs…" (length infos))]
         [callback (λ (bt ev)
                     (define fs (map (λ (info) (dict-ref info 'log-file)) infos))
                     ;; Dynamic, to avoid cyclic deps
                     (parameterize ([current-eventspace (make-eventspace)])
                       (define make-log-analysis-frame
                         (dynamic-require log-analysis.rkt  'make-log-analysis-frame))
                       (send (make-log-analysis-frame fs) show #t)))])
    (new message% [parent vp] [label "Filters:"])

    ;; Keys with a single value
    (define-values (single-keys multi-keys)
      (partition (λ (k) (= 1 (length (hash-ref h k))))
                 (hash-keys h)))

    (for ([k (in-list (sort-keys multi-keys))])
      (define v (hash-ref h k))
      (new button% [parent vp] [label (~a k)]
           [callback
            (λ (bt ev)
              (define slb
                (new search-list-box-frame% [parent fr] [label (~a k)]
                     [contents (sort (map ~v v) string<=?)]
                     [callback
                      (λ (idx str content)
                        (send slb show #f)
                        (define new-infos (filter-infos infos (list (cons k str))))
                        (fill-vp! new-infos (cons (cons k str) filters)))]))
              (void))]))

    (define filter-keys (map car filters))
    (for ([k (in-list (sort-keys single-keys))])
      (define parent
        (cond
          [(member k filter-keys)
           (define hp (new horizontal-panel% [parent vp]))
           (new button% [parent hp] [label "X"]
                [callback (λ (bt ev)
                            (define new-filters (dict-remove filters k))
                            (define new-infos (filter-infos orig-infos new-filters))
                            (set! infos #f) ; for GC
                            (fill-vp! new-infos new-filters))])
           hp]
          [else vp]))
      (new message% [parent parent] [label (format "~a: ~v" k (first (hash-ref h k)))]))

    (send fr end-container-sequence)
    (send fr reflow-container))

  (fill-vp! orig-infos '())
  fr)

(module+ main
  (send (make-log-navigator-frame) show #t))

(module+ drracket
  (require (submod ".." main)))
