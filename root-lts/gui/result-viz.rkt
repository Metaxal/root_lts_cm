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

(require "../flonum.rkt"
         "../gui-domain.rkt"
         "pasteboard.rkt"
         "pict.rkt"
         "plot-palette.rkt" ; registers 'white-palette
         (only-in "../from-lts-cm/misc.rkt" define-assoc)
         racket/flonum
         racket/sequence
         racket/class
         pict
         pict/snip
         plot
         plot/snip
         text-table/utils
         define2)

(provide result-viz
         make-result-viz-frame
         result-viz-frame%)

(define (flvector->points flv #:? [x0 0])
  (for/list ([x (in-flvector flv)]
             [i (in-naturals x0)])
    (list i x)))

(define ~r2 (~r* #:precision '(= 2))) ; also handles non-real values

;; more-plots: domain-dependent plots. Can actually be snips, like string-snip%.
(define (place-plots+infos
         #:! wt-seq #:! vt-seq #:! w<t-seq #:! p-act-seq #:! lg_cost-seq
         #:? [v<T #f] #:? [expansions #f]
         #:! more-plots #:! placer #:? [more-infos '()]
         #:? [register-plot-snip! void])
  (define d<nT> (flvector-length p-act-seq))
  (define n-v (flvector-length vt-seq))
  ;; Exclude the root node (depth 0, where v_1 = 1 by definition) from both the curve and all averages:
  (define v1 (if (> n-v 0) (flvector-ref vt-seq 0) 0.0))
  (define non-root-vt-seq (if (> n-v 1) (flvector-copy vt-seq 1) (flvector)))
  (define n-non-root-path (flvector-length non-root-vt-seq))
  (define sum-non-root-path (flvector-sum non-root-vt-seq))
  (define avg-v-path
    (and (> n-non-root-path 0)
         (/ sum-non-root-path (exact->inexact n-non-root-path))))
  ;; `expansions` includes the goal leaf; `expansions - 1` is non-terminal expansions (root + non-root),
  ;; so `expansions - 2` is the count of non-root non-terminal expansions contributing to `v<T - v1`.
  (define n-non-root-all (and expansions (- expansions 2)))
  (define sum-non-root-all (and v<T (> n-v 0) (max 0.0 (- v<T v1))))
  (define avg-v-all
    (and sum-non-root-all n-non-root-all (> n-non-root-all 0)
         (/ sum-non-root-all (exact->inexact n-non-root-all))))
  (define n-outside (and n-non-root-all (- n-non-root-all n-non-root-path)))
  (define avg-v-out
    (and sum-non-root-all n-outside (> n-outside 0)
         (/ (max 0.0 (- sum-non-root-all sum-non-root-path))
            (exact->inexact n-outside))))
  (define plot-width 800)
  (define plot-height 400)
  (define info-snip
    (new pict-snip%
         [pict
          (table->pict
           #:align (list lc-superimpose rc-superimpose)
           #:col-sep 5
           `(("d(nT)" ,d<nT>)
             .
             ,more-infos))]))
  (parameterize ([plot-pen-color-map   'white-palette]
                 [plot-brush-color-map 'white-palette]
                 [line-width           1.5])
    (cond
      [(= d<nT> 0)
       (insert-snip placer info-snip 'below-flushed)]
      [else
       ;; 1. lg_cost plot (first)
       (define ymax (flvector-max lg_cost-seq))
       (define log_cost×w<t-seq
         (for/flvector ([lgc lg_cost-seq] [w<t w<t-seq])
           (+ lgc (log w<t))))
       (define plot1
         (plot
          #:width plot-width #:height plot-height
          #:x-label "depth on solution path"
          (list (lines (flvector->points lg_cost-seq #:x0 1) #:color 1 #:label "lg_cost")
                (lines (flvector->points log_cost×w<t-seq #:x0 1) #:color 2 #:label "lg_cost×w<t")
                (hrule ymax #:style 'long-dash))))
       (register-plot-snip! plot1)
       (insert-snip placer plot1 'below-flushed)
       (insert-snip placer info-snip 'right)

       ;; 2. p(act) plot (second)
       (let ([p (plot
                 #:width plot-width #:height plot-height
                 #:y-min 0 #:y-max 1
                 #:x-label "depth on solution path"
                 (list (lines (flvector->points p-act-seq #:x0 0) #:color 1 #:label "p(act)")))])
         (register-plot-snip! p)
         (insert-snip placer p 'below-flushed plot1))

       ;; 3. vt plot (third, non-root pre-robust weight on solution path with non-root average lines)
       (when (> n-non-root-path 0)
         (let ([p (plot
                   #:width plot-width #:height plot-height
                   #:y-min 0
                   #:x-label "depth on solution path"
                   #:y-label "v_t (excl. root v_1 = 1)"
                   (filter
                    values
                    (list (lines (flvector->points non-root-vt-seq #:x0 1)
                                 #:color 1 #:label "v_t")
                          (and avg-v-path
                               (hrule avg-v-path #:style 'dot #:color 2 #:label "avg on path"))
                          (and avg-v-all
                               (hrule avg-v-all #:style 'dot #:color 3 #:label "avg all"))
                          (and avg-v-out
                               (hrule avg-v-out #:style 'dot #:color 4 #:label "avg outside path")))))])
           (register-plot-snip! p)
           (insert-snip placer p 'below-flushed)))

       ;; 4. log weights plot
       (let ([p (plot
                 #:width plot-width #:height plot-height
                 #:x-label "depth on solution path"
                 (list (lines (for/list ([v (in-flvector vt-seq)] [i (in-naturals)])
                                (list i (log v))) #:color 1 #:label "log v_t")
                       (lines (for/list ([w (in-flvector wt-seq)] [i (in-naturals)])
                                (list i (log w))) #:color 2 #:label "log w_t")
                       (lines (for/list ([w (in-flvector w<t-seq)] [i (in-naturals)])
                                (list i (log w))) #:color 3 #:label "log w_<t")
                       (lines (for/list ([w<t (in-flvector w<t-seq)] [wt (in-flvector wt-seq)] [i (in-naturals)])
                                (list i (- (log wt) (log (+ w<t wt))))) #:color 4 #:label "log w_t / w_≤t")))])
         (register-plot-snip! p)
         (insert-snip placer p 'below-flushed))

       ;; 5. policy loss plot
       (let ()
         (define ys (flvector-foldmap! (flvector-copy p-act-seq)
                                       #:op (λ (acc x) (- acc (log x)))
                                       #:init 0.))
         (define ys2
           (for/flvector ([y ys] [d (in-naturals 1)])
             (+ y (log d))))
         (define p
           (plot
            #:width plot-width #:height plot-height
            #:y-min 0
            #:x-label "depth on solution path"
            (list (lines (flvector->points ys #:x0 1) #:color 1 #:label "log 1/π")
                  (lines (flvector->points ys2 #:x0 1) #:color 2 #:label "log d/π"))))
         (register-plot-snip! p)
         (insert-snip placer p 'below-flushed))

       ;; domain-specific plots
       (when more-plots
         (for ([p (in-list more-plots)])
           (register-plot-snip! p)
           (insert-snip placer p 'below-flushed)))])))

;===========;
;=== GUI ===;
;===========;

(define result-viz-frame%
  (class frame%
    (init-field [set-step-proc void]
                [get-step-proc (λ () #f)])
    (super-new)
    (define/public (set-step! t)
      (set-step-proc t))
    (define/public (get-step)
      (get-step-proc))))

(define (make-result-viz-frame #:! result
                               #:? [label #f]
                               #:gui-domain [gui-dom #f]
                               #:? [state #f]
                               #:? [on-step-select #f]
                               #:? [init-step #f])
  (define-assoc (vt-seq wt-seq w<t-seq p-act-seq [lg_cost-seq #f] [v<T #f] [expansions #f]) result)

  (define d<nT> (flvector-length p-act-seq))
  (define w<T (and (> (flvector-length w<t-seq) 0)
                   (flvector-ref w<t-seq (- (flvector-length w<t-seq) 1))))
  (define lts-log-loss
    (if (> d<nT> 0)
        (- (log d<nT>)
           (for/sum ([p (in-flvector p-act-seq)])
             (log p)))
        0.0))
  (define √lts-loss
    (if (and w<T lg_cost-seq (> (flvector-length lg_cost-seq) 0))
        (* w<T (exp (apply max (sequence->list lg_cost-seq))))
        0.0))

  (define plot-snips '())
  (define current-step-cursor init-step)

  (define (update-snip-overlays!)
    (define renderers
      (and (number? current-step-cursor)
           (list (vrule current-step-cursor #:color "red" #:style 'long-dash #:width 2))))
    (for ([snip (in-list plot-snips)])
      (when (is-a? snip 2d-plot-snip%)
        (send snip set-overlay-renderers renderers))))

  (define (set-step! t)
    (set! current-step-cursor t)
    (define (do-update) (update-snip-overlays!))
    (define esp (and frame (send frame get-eventspace)))
    (if (and esp (eq? (current-thread) (eventspace-handler-thread esp)))
        (do-update)
        (if esp
            (parameterize ([current-eventspace esp])
              (queue-callback do-update))
            (do-update))))

  (define (register-plot-snip! snip)
    (when (is-a? snip 2d-plot-snip%)
      (set! plot-snips (cons snip plot-snips))
      (when on-step-select
        (send snip set-mouse-event-callback
              (λ (snip-obj ev x y)
                (when (and x (send ev button-down? 'left))
                  (define d (exact-round x))
                  (when (and (exact-integer? d) (<= 0 d d<nT>))
                    (on-step-select d))))))))

  (define (update-all)
    (set! plot-snips '())
    ;; Get the editor from the canvas to modify its content.
    (define editor (send canvas get-editor))
    (define placer (make-snip-placer editor))
    (send editor begin-edit-sequence)
    (send editor erase) ; Clear existing content
    (define more-infos
      `(("LTS log loss" ,(~r2 lts-log-loss))
        ("LTS loss" ,(~r2 (exp lts-log-loss)))
        ("√LTS loss" ,(~r2 √lts-loss))))
    (parameterize ([plot-pen-color-map   'white-palette]
                   [plot-brush-color-map 'white-palette]
                   [line-width           1.5])
      (place-plots+infos #:wt-seq wt-seq #:vt-seq vt-seq #:w<t-seq w<t-seq
                         #:p-act-seq p-act-seq #:lg_cost-seq lg_cost-seq
                         #:v<T v<T #:expansions expansions
                         #:placer placer
                         #:more-plots
                         (and (> d<nT> 0) gui-dom ((gui-domain-result-viz-plots gui-dom) result #:state state))
                         #:more-infos more-infos
                         #:register-plot-snip! register-plot-snip!))
    (when current-step-cursor
      (update-snip-overlays!))
    (send editor end-edit-sequence))

  (define frame (new result-viz-frame%
                     [label (or label "Result visualization")]
                     [x 0]
                     [y 0]
                     [set-step-proc set-step!]
                     [get-step-proc (λ () current-step-cursor)]))
  (define main-panel (new vertical-panel% [parent frame]))
  (define canvas (new editor-canvas%
                      [parent main-panel]
                      [editor (new fixed-pasteboard%)]
                      [min-height 400]))
  (define-values (screen-width screen-height) (get-display-size))
  (send frame resize 1000 screen-height)

  (update-all)
  frame)

(define (result-viz result
                    #:? [label #f]
                    #:? [gui-domain #f]
                    #:? [state #f]
                    #:? [on-step-select #f]
                    #:? [init-step #f])
  (define fr
    (make-result-viz-frame #:label label
                           #:result result
                           #:gui-domain gui-domain
                           #:state state
                           #:on-step-select on-step-select
                           #:init-step init-step))
  (send fr show #t)
  fr)

(module+ test
  (require rackunit)
  (let ()
    (define res
      `((vt-seq . ,(flvector 0.2 0.3 0.4))
        (wt-seq . ,(flvector 0.2 0.25 0.3))
        (w<t-seq . ,(flvector 0.2 0.45 0.75))
        (p-act-seq . ,(flvector 0.5 0.4 0.6))
        (lg_cost-seq . ,(flvector 1.0 1.2 0.8))
        (v<T . 2.1)
        (expansions . 10)))
    (define selected-step #f)
    (define fr
      (make-result-viz-frame
       #:result res
       #:init-step 1
       #:on-step-select (λ (d) (set! selected-step d))))
    (check-pred (is-a?/c result-viz-frame%) fr)
    (check-equal? (send fr get-step) 1)
    (send fr set-step! 2)
    (check-equal? (send fr get-step) 2)
    (send fr set-step! #f)
    (check-equal? (send fr get-step) #f))
  ;; Already solved at root (depth 0)
  (let ()
    (define res0
      `((vt-seq . ,(flvector))
        (wt-seq . ,(flvector))
        (w<t-seq . ,(flvector))
        (p-act-seq . ,(flvector))
        (lg_cost-seq . ,(flvector))
        (v<T . 0.0)
        (expansions . 1)))
    (define fr0 (make-result-viz-frame #:result res0 #:init-step 0))
    (check-pred (is-a?/c result-viz-frame%) fr0)))
