#lang racket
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

(require racket/gui/base
         racket/flonum
         racket/fixnum
         "from-lts-cm/misc.rkt"
         "from-lts-cm/show-world.rkt"
         pict
         text-table/utils
         "assoc-logger.rkt"
         "cdb.rkt"
         "domain.rkt"
         "flonum.rkt"
         "gui-domain.rkt"
         "gui/domain-video.rkt"
         "root-lts.rkt"
         "gui/pict.rkt"
         "gui/result-viz.rkt"
         (only-in "misc.rkt" existing-file? false-or-existing-file?)
         global
         define2
         (only-in "search-and-learn-server.rkt"
                  *test-from*
                  *visits-slack-factor-test*
                  *max-visits-test*
                  *policy-ε-mix*
                  *wt-robust?*
                  *βw-depth-init*
                  *pruning?*
                  *soft-pruning?*
                  *lts?*
                  hp-ref
                  resolve-log-path
                  extract-test-hps
                  apply-test-hps-to-globals!
                  cli-flag-value
                  cli-has-flag?))

(provide (all-defined-out)
         hp-ref
         resolve-log-path
         extract-test-hps)

(define-global:real *replay-speed* 0.1 "Pause during replay of actions")

(define-global:boolean *p-acts?* #false "Display (gui) the probabilities of the actions?")

;;; Run this from terminal, as CDBs can take too much memory for DrR

(define (ask-integer low high
                     #:? [parent #f]
                     #:? [title "Choose an integer"]
                     #:? [prompt (format "Enter an integer between ~a and ~a" low high)])
  (get-text-from-user
   title
   prompt
   parent
   (number->string high)
   '(disallow-invalid)
   #:validate
   (λ (str)
     (define x (string->number str))
     (and (exact-integer? x)
          (<= low x high)))))

(define (list->monotone-increasing-list l)
  (for/fold ([res '()] [xmax -inf.0] #:result (reverse res))
            ([c l])
    (define new-xmax (max xmax c))
    (values (cons new-xmax res) new-xmax)))

(module+ test
  (require rackunit)
  (check-equal?
   (list->monotone-increasing-list '(1. 4. 2. 4. 5. 3.))
   '(1.0 4.0 4.0 4.0 5.0 5.0))
  (let ()
    (define dom (domain/kw #:n-actions 2 #:state? any/c #:transition (λ (s a) s) #:solved? (λ (s) #f)))
    (define mock-dom (gui-domain/kw dom #:label "test" #:state->pict (λ (s) (blank)) #:action-codes '(a b)))
    (define observed-state #f)
    (define observed-parent-state #f)
    (define observed-act #f)
    (define observed-depth #f)
    (define mock-predictor
      (λ (state nd)
        (set! observed-state state)
        (set! observed-parent-state (node-parent-state nd))
        (set! observed-act (node-act nd))
        (set! observed-depth (node-depth nd))
        (values (flvector 0.5 0.5) -2.0)))
    (define s->p (make-stack->pict #:gui-domain mock-dom #:predictor mock-predictor))
    (check-pred pict? (s->p (list (stack-elt 's0 #f))))
    (check-equal? observed-state 's0)
    (check-equal? observed-parent-state 's0)
    (check-equal? observed-act #f)
    (check-equal? observed-depth 0)
    (check-pred pict? (s->p (list (stack-elt 's1 1) (stack-elt 's0 #f))))
    (check-equal? observed-state 's1)
    (check-equal? observed-parent-state 's0)
    (check-equal? observed-act 1)
    (check-equal? observed-depth 1)
    (define s->p2 (make-stack->pict #:gui-domain mock-dom #:predictor mock-predictor
                                    #:avg-vt 0.05 #:max-vt 0.1))
    (check-pred pict? (s->p2 (list (stack-elt 's0 #f))))
    (with-globals ([*p-acts?* #t])
      (check-pred pict? (s->p (list (stack-elt 's0 #f)) 1))
      (check-pred pict? (s->p2 (list (stack-elt 's1 1) (stack-elt 's0 #f)) 1)))))

;; The stack is a list of stack-elt. The first elt is the latest.
(struct stack-elt (state last-action) #:prefab)

;; seq-dict: (dict/c symbol? sequence)
;;  If contains the sequence for 'act-seq, used as the replay sequence.
;;  Other included sequences are displayed as is per step.
;; Notice: it may be necessary to surround with
;;   (parameterize ([current-eventspace (make-eventspace)]) ...)
(define (gui-domain-frame gui-dom state
                          #:? [problem-idx #f]
                          #:? [seq-dict '()]
                          #:? [bottom-pict (λ (stack [chosen-act #f]) (blank))]
                          #:? [on-step-changed #f]
                          #:? [set-step-box #f])
  (assert (gui-domain? gui-dom))
  (define action-codes        (gui-domain-action-codes        gui-dom))
  (define mouse-event->action (gui-domain-mouse-event->action gui-dom))
  (define state->pict         (gui-domain-state->pict         gui-dom))
  (define label               (gui-domain-label               gui-dom))
  (define solution?           (domain-solved?                 gui-dom))
  (define do-action           (domain-transition              gui-dom))
  (define key-event->action
    (λ (ev) (and action-codes (index-of action-codes (send ev get-key-code)))))
  (define user-actions-label
    (and action-codes (string-join (map ~a action-codes) " ")))

  (assert (dict? seq-dict))
  ;; Make sure dict of vector
  (define seq-dict-vecs
    (for/list ([(k v) (in-dict seq-dict)])
      (cons k (if (vector? v) v (for/vector ([x v]) x)))))

  (define act-seq (dict-ref seq-dict-vecs 'act-seq (vector))) ; make sure it's a vector
  (define stack (list (stack-elt state #f)))
  (define t 0)
  (define on-sequence? #t)
  (define thrd #f) ; thread for automatic replay

  (define (kill-thrd!)
    (when thrd
      (kill-thread thrd)
      (set! thrd #f)))

  (define header
    (vl-append
     (hbl-append (text "Enter: " '(bold)) (text "run ")
                 (text "Space: " '(bold)) (text "step ")
                 (text "Backspace: " '(bold)) (text "undo ")
                 (text "Home: " '(bold)) (text "reset ")
                 (text "End: " '(bold)) (text "end "))
     (if user-actions-label (text (string-append "User:  " user-actions-label)) (blank))))

  (define pict-cache #f)
  (define state-pict-cache #f)

  (define (make-pict)
    (define state (stack-elt-state (first stack)))
    (define state-pict (state->pict state))
    (set! state-pict-cache state-pict)
    (define p
      (hb-append
       (vl-append
        header
        state-pict
        (text (format "t: ~a" t))
        (if (solution? state) (text "Solution found" '() 20) (blank))
        (cond
          [on-sequence?
           ;; Align the labels to the right
           (define label-pics
             (for/list ([lbl (in-dict-keys seq-dict-vecs)])
               (cond [(pict? lbl) lbl]
                     [(eq? lbl 'act-seq) (text "action:")]
                     [else (text (format "~a:" lbl))])))
           (define label-width (apply max 0 (map pict-width label-pics)))
           (apply
            vl-append
            (for/list ([(_lbl seq) (in-dict seq-dict-vecs)]
                       [label-pic (in-list label-pics)])
              (define x (if (< t (vector-length seq)) (vector-ref seq t) '?))
              (define val-pic
                (cond [(pict? x) x]
                      [(and (rational? x) (inexact? x)) (text (~r x #:precision '(= 4)))]
                      [else (text (~a x))]))
              (hc-append 2
                         (rc-superimpose (blank label-width 0) label-pic)
                         val-pic)))]
          [else (blank)])
        (let ([chosen-act (and on-sequence?
                               (< t (vector-length act-seq))
                               (vector-ref act-seq t))])
          (if (procedure-arity-includes? bottom-pict 2)
              (bottom-pict stack chosen-act)
              (bottom-pict stack))))))
    (when on-step-changed
      (on-step-changed (and on-sequence? t)))
    (set! pict-cache p)
    p)

  (define (action! act #:? [pict? #t])
    (define state (stack-elt-state (first stack)))
    (define state2 (do-action state act))
    (set! stack (cons (stack-elt state2 act) stack))
    (set! t (+ t 1))
    (when pict? (make-pict)))

  (define (go-to-step! d)
    (kill-thrd!)
    (set! stack (list (last stack)))
    (set! t 0)
    (set! on-sequence? #t)
    (for ([act (in-vector act-seq)]
          [i (in-range d)])
      (action! act #:pict? #false))
    (make-pict))

  ;; The user choose its own action. We're not on-sequence anymore.
  (define (gui-action! act)
    (kill-thrd!)
    (set! on-sequence? #f)
    (action! act))

  (define fr
    (show-world
     #:label label
     #:pict-init (make-pict)
     #:on-mouse-event
     (λ (ev)
       (when mouse-event->action
         (define-values (x0 y0) (lt-find pict-cache state-pict-cache))
         (define x (- (send ev get-x) x0))
         (define y (- (send ev get-y) y0))
         (define state (stack-elt-state (first stack)))
         (define act (mouse-event->action state ev x y))
         (and act (gui-action! act))))
     #:on-key
     (λ (ev)
       (define act (key-event->action ev))
       (cond
         [act
          (gui-action! act)]
         [else
          (define key (send ev get-key-code))
          (case key
            [(home)
             (go-to-step! 0)]
            [(end)
             (go-to-step! (vector-length act-seq))]
            [(#\backspace) ; undo
             (kill-thrd!)
             (unless (empty? (rest stack))
               (set! stack (rest stack))
               (set! t (- t 1))
               (when (= t 0) (set! on-sequence? #t))
               ;; We could also cache the picture, but this would take more memory.
               (make-pict))]
            [(#\space)
             (kill-thrd!)
             (when (and on-sequence? (< t (vector-length act-seq)))
               (action! (vector-ref act-seq t)))]
            [(#\return)
             (kill-thrd!)
             (when on-sequence?
               (set! thrd
                     (thread (λ ()
                               (let loop ()
                                 (when (< t (vector-length act-seq))
                                   (define new-pict (action! (vector-ref act-seq t)))
                                   (send fr set-pict! new-pict)
                                   (sleep/yield (*replay-speed*))
                                   (loop)))))))]
            [else #f])]))))
  (define menu-bar (new menu-bar% [parent fr]))
  (define file-menu (new menu% [parent menu-bar] [label "&File"]))
  (new menu-item% [parent file-menu] [label "Save snapshot as PNG…"]
       [callback (λ (mi ev)
                   (define default-fn
                     (format "~a~a-t~a.png"
                             (or (domain-file-prefix gui-dom) "snapshot")
                             (if problem-idx (format "-~a" problem-idx) "")
                             t))
                   (define p (put-file "Save snapshot to..." fr #f default-fn "png" '() '(("PNG image" "*.png"))))
                   (when (and p pict-cache)
                     (send (pict->bitmap pict-cache) save-file p 'png)))])
  (new menu-item% [parent file-menu] [label "Save video..."]
       [callback (λ (mi ev)
                   (define default-filename
                     (format "~a~a.mp4"
                             (or (domain-file-prefix gui-dom) "video")
                             (if problem-idx (format "-~a" problem-idx) "")))
                   (define output-path
                     (put-file
                      "Save video to..."
                      fr
                      #f
                      default-filename
                      "mp4"
                      '()
                      '(("MP4 Video" "*.mp4"))))
                   (when output-path
                     (gui-domain-save-video
                      gui-dom
                      #:state state
                      #:actions act-seq
                      #:ask ask/yes
                      #:output-path output-path)))])
  (define go-menu (new menu% [parent menu-bar] [label "&Go"]))
  (new menu-item% [parent go-menu] [label "Go to &step…"]
       [callback (λ (mi ev)
                   (define d (ask-integer 0 (vector-length act-seq)
                                          #:parent fr
                                          #:title "Go to step"
                                          #:prompt (format "Enter a step between 0 and ~a" (vector-length act-seq))))
                   (when d (send fr set-pict! (go-to-step! (string->number d)))))])
  (when (box? set-step-box)
    (set-box! set-step-box
              (λ (d)
                (when (and (send fr is-shown?)
                           (exact-integer? d)
                           (<= 0 d (vector-length act-seq)))
                  (queue-callback (λ ()
                                    (when (send fr is-shown?)
                                      (send fr set-pict! (go-to-step! d)))))))))
  fr)

;; Creates a one-instance-at-a-time solver given a hyperparameter dict.
;; Adapted from `solve-test` in "search-and-learn-worker.rkt"
;; If `serial?`, the pb is assumed to be serialized and will be automatically deserialized
;; Notice: the cdb is asked for explicitly because it must be open and closed outside (because shared,
;;  and because probably we don't want to spend time opening it here at each call).
(define (solve #:hp-dict hps #:cdb cdb #:state pb-maybe-serial #:! serial? #:ctx-callback [user-ctx-callback #f])

  (define test-hps (extract-test-hps hps))
  (define-assoc (domain-file collect-contexts-id max-visits-test
                             policy-ε-mix wt-robust? lts?
                             βw-depth
                             visits-slack-factor-test
                             pruning? soft-pruning?)
    test-hps)
  (when (or (dict-ref hps 'cli-βw-depth-set? #f) (not (CDB-βw-depth cdb)))
    (set-CDB-βw-depth! cdb (real->double-flonum βw-depth)))

  (define the-domain              (dynamic-require-domain domain-file))
  (define domain-collect-contexts (dynamic-require (resolve-domain-file domain-file) collect-contexts-id))

  (define wrap (if lts? lts-rerooter-wrapper values))
  (define predictor
    (CDB-predictor
     #:collect-contexts domain-collect-contexts
     #:cdb cdb
     #:policy-ε-mix policy-ε-mix
     #:ctx-callback user-ctx-callback))
  (define deserialize (domain-deserialize the-domain))

  (root-lts the-domain
            (if serial? (deserialize pb-maybe-serial) pb-maybe-serial)
            #:max-visits max-visits-test
            #:pruning? pruning?
            #:soft-pruning? soft-pruning?
            #:wt-robust? wt-robust?
            #:result-collect #true
            #:visits-slack-factor visits-slack-factor-test
            #:get-p-acts+log-ut (wrap predictor)))

;; Returns a pict with the action probabilities rerooting weight
;; predictor: domain-state root-lts-node -> p-acts log-ut
;;   See in particular `CDB-predictor`
;; &more-pict: box? ; must contain a pict?
(define (make-stack->pict #:gui-domain gui-dom
                          #:predictor predictor
                          #:? [&more-pict (box (blank))]
                          #:? [avg-vt #f]
                          #:? [max-vt #f]
                          #:? [step-seq #f])
  (λ (stack [chosen-act #f])
    (match-define (stack-elt state last-act) (first stack))
    (define depth (- (length stack) 1))
    (define parent-state
      (if (= depth 0)
          state
          (stack-elt-state (second stack))))
    (define step
      (cond
        [(= depth 0) 1]
        [(and (fxvector? step-seq) (< (- depth 1) (fxvector-length step-seq)))
         (fxvector-ref step-seq (- depth 1))]
        [(and (fxvector? step-seq) (> (fxvector-length step-seq) 0))
         (+ (fxvector-ref step-seq (- (fxvector-length step-seq) 1))
            (- depth (fxvector-length step-seq)))]
        [else (+ depth 1)]))
    (define-values (vp-acts log-ut)
      (predictor state
                 (make-mock-node #:state state
                                 #:parent-state parent-state
                                 #:last-action last-act
                                 #:depth depth
                                 #:step step)))
    (define vt (if (= depth 0) 1.0 (flsigmoid (exact->inexact log-ut))))
    (define p-acts (sequence->list vp-acts))
    (define n-cols (length p-acts))
    (define more-p (if (box? &more-pict) (unbox &more-pict) &more-pict))
    (define chosen-idx
      (cond
        [(exact-integer? chosen-act) chosen-act]
        [(and (gui-domain-action-codes gui-dom) chosen-act)
         (index-of (gui-domain-action-codes gui-dom) chosen-act)]
        [else #f]))
    (vl-append
     5
     more-p
     (ht-append
      10
      (if (*p-acts?*)
          (table->pict
           #:col-sep 5
           (list
            (probs->picts p-acts #:chosen-idx chosen-idx)
            (map (~r* #:precision '(= 6)) p-acts)
            (for/list ([code (or (gui-domain-action-codes gui-dom)
                                 (make-list n-cols ""))]
                       [i (in-naturals)])
              (if (and chosen-idx (= i chosen-idx))
                  (colorize (text (~a code) '(bold)) "darkgreen")
                  code))
            (for/list ([i (in-range n-cols)])
              (if (and chosen-idx (= i chosen-idx))
                  (colorize (text (~a i) '(bold)) "darkgreen")
                  i))))
          (blank))
      (if (and avg-vt (> avg-vt 0.))
          (let ()
            (define r (/ vt avg-vt))
            (define M (max 2.0 (if (and max-vt (> max-vt 0.)) (/ max-vt avg-vt) 2.0)))
            (define p-rel
              (min 1.0 (max 0.0 (if (<= r 1.0)
                                    (* 0.5 r)
                                    (+ 0.5 (* 0.5 (/ (- r 1.0) (- M 1.0))))))))
            (vc-append
             (text "v / avg")
             (text (format "~a×" (~r r #:precision '(= 2))))
             (table->pict
              (list (probs->picts (list (- 1. p-rel) p-rel))
                    '("¬√" "√")))))
          (let ([vt-clamped (min 1.0 (max 0.0 vt))])
            (vc-append
             (text "(¬robust)")
             (text (~r vt #:precision '(= 8)))
             (table->pict
              (list (probs->picts (list (- 1. vt-clamped) vt-clamped))
                    '("¬√" "√"))))))))))

(define (hp-dict->gui-domain hp-dict)
  (define raw-domain-file (dict-ref hp-dict 'domain-file))
  (define domain-file (resolve-domain-file raw-domain-file))
  (unless (existing-file? domain-file)
    (error 'replay-gui "domain-file not found: ~v" raw-domain-file))
  (dynamic-require-gui-domain (path-only domain-file)))

(define (play-result #:state pb
                     #:? [problem-idx #f]
                     #:! serial?
                     #:hp-dict hp-dict
                     #:search-result result
                     #:cdb cdb
                     #:? [on-step-changed #f]
                     #:? [set-step-box #f])

  (define test-hps (extract-test-hps hp-dict))
  (define-assoc (domain-file collect-contexts-id policy-ε-mix βw-depth)
    test-hps)
  (when (or (dict-ref hp-dict 'cli-βw-depth-set? #f) (not (CDB-βw-depth cdb)))
    (set-CDB-βw-depth! cdb (real->double-flonum βw-depth)))
  (define gui-dom (hp-dict->gui-domain test-hps))

  (when (list? result)
    (for ([key '(status depth iter visited expansions n-skipped visited-hash-count w1 w<T v1 v<T log-u<T
                         avg-n-cfs time-ms)])
      (writeln (cons key (dict-ref result key '???))))
    (define vt-seq (and (result-solved? result)
                        (dict-ref result 'vt-seq #f)))
    (define non-root-vt-seq
      (and (flvector? vt-seq)
           (if (> (flvector-length vt-seq) 1)
               (flvector-copy vt-seq 1)
               vt-seq)))
    (define avg-vt
      (and (flvector? non-root-vt-seq)
           (> (flvector-length non-root-vt-seq) 0)
           (/ (flvector-sum non-root-vt-seq) (flvector-length non-root-vt-seq))))
    (define max-vt
      (and (flvector? non-root-vt-seq)
           (> (flvector-length non-root-vt-seq) 0)
           (flvector-max non-root-vt-seq)))
    (define gui-dict
      (cond
        [(result-solved? result)
         (define-assoc (act-seq w<t-seq wt-seq p-act-seq step-seq lg_cost-seq) result)
         (define v<t-seq     (dict-ref result 'v<t-seq #f))
         (define 1/wt-seq    (map / (sequence->list wt-seq)))
         (define 1/p-act-seq (map / (sequence->list p-act-seq)))

         ;; WARNING: The vt printed by the sequence and the one from the below predictor are sometimes
         ;; different! (e.g. sokoban)
         (define cost-seq (map exp (sequence->list lg_cost-seq)))
         (define max-cost-seq (list->monotone-increasing-list cost-seq))

         (define v/avg-seq
           (and avg-vt (> avg-vt 0.)
                (for/flvector ([v (in-flvector vt-seq)])
                  (/ v avg-vt))))

         (append
          (list (cons 'act-seq     act-seq) ; must be named act-seq
                (cons "p(act)"     p-act-seq)
                (cons "1/p(act)"   1/p-act-seq)
                (cons 'wt          wt-seq)
                (cons '1/wt        1/wt-seq)
                (cons 'vt          vt-seq)) ; starts at root
          (if v/avg-seq (list (cons "v/avg" v/avg-seq)) '())
          (list (cons 'w<t         (cons '? (sequence->list w<t-seq)))) ; starts at first child, padded for root
          (if v<t-seq (list (cons 'v<t (cons '? (sequence->list v<t-seq)))) '())
          (list (cons "t(search)"  step-seq)
                (cons 'cost        (cons '? cost-seq))
                (cons 'max-cost    (cons '? max-cost-seq))))]
        [else '()]))

    (define &more-pict (box (blank)))
    (define-ctx-callback (ctx-callback #:ctxs ctxs
                                       #:rows rows
                                       #:n-selected-rows n-selected-rows
                                       #:domain-state domain-state
                                       #:nd nd
                                       #:p-acts p-acts
                                       #:log-ut _log-ut)
      (set-box! &more-pict
                (text (format "#known contexts: ~a / ~a\n" n-selected-rows (fxvector-length ctxs)))))
    (define collect-contexts (dynamic-require (resolve-domain-file domain-file) collect-contexts-id))
    (define predictor (CDB-predictor #:collect-contexts collect-contexts
                                     #:cdb cdb
                                     #:policy-ε-mix policy-ε-mix
                                     #:ctx-callback ctx-callback))
    (define state (if serial? ((domain-deserialize gui-dom) pb) pb))
    (gui-domain-frame gui-dom state
                      #:seq-dict gui-dict
                      #:problem-idx problem-idx
                      #:bottom-pict (make-stack->pict #:gui-domain gui-dom
                                                      #:predictor predictor
                                                      #:&more-pict &more-pict
                                                      #:avg-vt avg-vt
                                                      #:max-vt max-vt
                                                      #:step-seq (and (result-solved? result)
                                                                      (dict-ref result 'step-seq #f)))
                      #:on-step-changed on-step-changed
                      #:set-step-box set-step-box)))

(define (replay-loop #:! cdb-file
                     #:! problems
                     #:! serial? ; are the problems provided in serialized form?
                     #:hp-dict hps
                     #:! solve? ; attempt to solve the selected problems?
                     #:? [idxs '()]
                     #:? [actions? #t]
                     #:? [disp-result? #f]
                     #:? [result-viz? #f])
  (define problems-vec (if (vector? problems) problems (for/vector ([p (in-list problems)]) p)))
  (define n-problems (vector-length problems-vec))
  (define open-frames '())
  (define (close-all-frames!)
    (for ([fr (in-list open-frames)])
      (when (send fr is-shown?)
        (send fr show #f))))
  (with-handlers ([exn:break? (λ (e)
                                (close-all-frames!)
                                (exit 0))])
    (with-open-cdb cdb-file #:timev? #true
      (λ (cdb)
        (if (dict-ref hps 'cli-βw-depth-set? #f)
            (set-CDB-βw-depth! cdb (real->double-flonum (dict-ref hps 'βw-depth)))
            (when (CDB-βw-depth cdb)
              (set! hps (dict-set hps 'βw-depth (exact->inexact (CDB-βw-depth cdb))))))
        (for-each writeln hps)
        (newline)
        (define gui-dom (hp-dict->gui-domain hps))
        (unless (= (CDB-policy-n-cols cdb) (domain-n-actions gui-dom))
          (error 'replay-gui
                 (string-append
                  "Domain action count mismatch: the CDB has ~a policy columns (actions), but the domain has ~a.\n"
                  "Possible cause: the CDB was trained on a different domain or action space.")
                 (CDB-policy-n-cols cdb)
                 (domain-n-actions gui-dom)))
        (define deserialize (domain-deserialize gui-dom))
        (define state->string (domain-state->string gui-dom))
        (let loop ([idxs idxs])
          (define default-idx (if (empty? idxs) (random n-problems) (first idxs)))
          (printf "\nEnter problem index, 'exit' or Enter [~a]: " default-idx)
          (define cmd (read-line))
          (define idx
            (cond [(or (eof-object? cmd) (equal? cmd "exit")) "exit"]
                  [(string=? cmd "") default-idx]
                  [(string->number cmd)]
                  [else cmd]))
          (cond
            [(equal? idx "exit")
             (close-all-frames!)]
            [(not (and (exact-integer? idx) (<= 0 idx (- n-problems 1))))
             (printf "Index ~v is invalid or out of range [0, ~a]\n" idx (- n-problems 1))
             (loop (if (empty? idxs) '() (rest idxs)))]
            [else
             (define pb-serial (vector-ref problems-vec idx))
             (define pb (if serial? (deserialize pb-serial) pb-serial))
             (printf "problem idx: ~a\n" idx)
             (displayln (state->string pb))
             (define result
               (if solve?
                   (solve #:hp-dict hps #:cdb cdb #:state pb #:serial? #false)
                   '((status . not-attempted))))
             (when (and actions? (result-solved? result))
               (displayln "Actions of the solution path:")
               (writeln (dict-ref result 'act-seq)))
             (when disp-result?
               (displayln "Full result:")
               (for-each writeln result)
               (newline))
             (define viz-fr #f)
             (define &set-step (box #f))
             (define esp (make-eventspace))
             (when (and result-viz? (result-solved? result))
               (parameterize ([current-eventspace esp])
                 (set! viz-fr
                       (result-viz result
                                   #:label (format "Problem ~a" idx)
                                   #:state pb
                                   #:gui-domain gui-dom
                                   #:init-step 0
                                   #:on-step-select (λ (d)
                                                      (define go! (unbox &set-step))
                                                      (when go! (go! d)))))))
             (define fr
               (parameterize ([current-eventspace esp])
                 (play-result #:state pb #:serial? #false #:problem-idx idx
                              #:hp-dict hps #:search-result result #:cdb cdb
                              #:set-step-box &set-step
                              #:on-step-changed (λ (step)
                                                  (when (and viz-fr (send viz-fr is-shown?))
                                                    (send viz-fr set-step! step))))))
             (when viz-fr
               (set! open-frames (cons viz-fr open-frames)))
             (set! open-frames (cons fr open-frames))
             (loop (if (empty? idxs) '() (rest idxs)))]))))))

(module+ main
  (define-global *cdb* #f "CDB file. Use the one in the log file by default." false-or-existing-file? values)
  (define-global:boolean *solve?* #true "Try to solve the given problems?")
  (define-global:boolean *actions?* #true "Display (terminal) the sequence of actions found?")
  (define-global:boolean *result?* #false "Display (terminal) the whole result dictionary?")
  (define-global:boolean *result-viz?* #true "Visualize result gradients weights and more?" '("--viz"))
  (define-global *idxs* '()
    "List of (test) problems indices"
    (λ (l) (and (list? l) (andmap number? l)))
    (λ (s) (with-input-from-string (string-append "(" s ")") read)))
  (define-global *problems* #f "Problems to look at (default: test problems of log file)"
    false-or-existing-file?
    values)

  ;; Pre-load test defaults from --log or --test-from before parsing CLI flags so any flag can override them.
  (define pre-log-path (cli-flag-value '("--log" "--test-from")))
  (when pre-log-path
    (unless (file-exists? pre-log-path)
      (error 'replay-gui "Log file does not exist: ~v" pre-log-path))
    (apply-test-hps-to-globals! (log-file-info pre-log-path)))

  (when (and (cli-has-flag? '("--soft-pruning"))
             (cli-has-flag? '("--pruning")))
    (error 'replay-gui "Cannot enable both --pruning and --soft-pruning"))

  (define cli-βw-depth-set? (cli-has-flag? '("--βw-depth-init" "--beta-w-depth-init" "--βw-depth" "--wγ")))

  (void
   (globals->command-line
    #:globals
    (list *test-from* *solve?* *cdb* *actions?* *idxs* *p-acts?* *result?* *result-viz?* *problems*
          *replay-speed*
          *max-visits-test* *visits-slack-factor-test* *policy-ε-mix*
          *wt-robust?* *βw-depth-init*
          *lts?* *pruning?* *soft-pruning?*)))

  (cond
    [(and (*soft-pruning?*) (not (cli-has-flag? '("--pruning"))))
     (*pruning?* #false)]
    [(and (cli-has-flag? '("--pruning")) (not (cli-has-flag? '("--soft-pruning"))))
     (*soft-pruning?* #false)])

  (define log-path (*test-from*))
  (assert log-path)

  (define hps (log-file-info log-path))
  (define base-test-hps (extract-test-hps hps))
  (define-assoc (cdb-out cdb-in test-only? test-file) base-test-hps)
  (define test-hps
    (dict-set* base-test-hps
               'max-visits-test (*max-visits-test*)
               'visits-slack-factor-test (*visits-slack-factor-test*)
               'policy-ε-mix (*policy-ε-mix*)
               'wt-robust? (*wt-robust?*)
               'βw-depth (*βw-depth-init*)
               'lts? (*lts?*)
               'pruning? (*pruning?*)
               'soft-pruning? (*soft-pruning?*)
               'cli-βw-depth-set? cli-βw-depth-set?))
  (define problems-file (or (*problems*) test-file))
  (unless problems-file
    (error 'replay-gui "No test problems file found in log and none specified with --problems"))
  (define resolved-pb-file (resolve-log-path problems-file))
  (unless (existing-file? resolved-pb-file)
    (error 'replay-gui "Test problems file does not exist: ~v" problems-file))
  (define problems (file->value resolved-pb-file))
  (define cdb-file (or (*cdb*) (if test-only? cdb-in cdb-out)))
  (unless cdb-file
    (error 'replay-gui "No CDB file recorded in log and none specified with --cdb"))
  (define resolved-cdb-file (resolve-log-path cdb-file))
  (unless (existing-file? resolved-cdb-file)
    (error 'replay-gui "CDB file does not exist: ~v. Specify an existing CDB with --cdb <file>." cdb-file))

  (replay-loop #:cdb-file resolved-cdb-file
               #:problems problems
               #:serial? #true
               #:hp-dict test-hps
               #:solve? (*solve?*)
               #:idxs (*idxs*)
               #:disp-result? (*result?*)
               #:actions? (*actions?*)
               #:result-viz? (*result-viz?*)))

(module+ test
  ;; Test hp-ref
  (let ([hps '((foo . 10) (*bar* . 20))])
    (check-equal? (hp-ref hps 'foo) 10)
    ;; Legacy *bar* or missing key must raise an error
    (check-exn exn:fail? (λ () (hp-ref hps 'bar)))
    (check-exn exn:fail? (λ () (hp-ref hps 'baz))))

  ;; Test extract-test-hps & apply-test-hps-to-globals!
  (let ([sample-hps '((domain-file . "domains/stp/stp.rkt")
                      (collect-contexts-id . collect-contexts)
                      (max-visits . 100)
                      (max-visits-test . 500)
                      (visits-slack-factor-test . 2.0)
                      (policy-ε-mix . 0.002)
                      (wt-robust? . #t)
                      (βw-depth . 0.123)
                      (lts? . #f)
                      (pruning? . #t)
                      (soft-pruning? . #f)
                      (test-only? . #f)
                      (cdb-in . #f)
                      (cdb-out . #f)
                      (test-file . #f)
                      (problems-file . #f))])
    (define test-hps (extract-test-hps sample-hps))
    (check-equal? (dict-ref test-hps 'max-visits-test) 500)
    (check-equal? (dict-ref test-hps 'visits-slack-factor-test) 2.0)
    (check-equal? (dict-ref test-hps 'βw-depth) 0.123)
    (check-equal? (dict-ref test-hps 'lts?) #f)
    (check-equal? (dict-ref test-hps 'test-only?) #f)
    (with-globals ([*max-visits-test* 10000]
                   [*visits-slack-factor-test* 1.0]
                   [*βw-depth-init* 0.5])
      (apply-test-hps-to-globals! test-hps)
      (check-equal? (*max-visits-test*) 500)
      (check-equal? (*visits-slack-factor-test*) 2.0)
      (check-equal? (*βw-depth-init*) 0.123))

    ;; Backward compatibility: logs recorded before soft-pruning?, βw-depth, or lts? renames
    (define legacy-hps
      (dict-set* (dict-remove (dict-remove (dict-remove sample-hps 'soft-pruning?) 'βw-depth) 'lts?)
                 'wt-gamma 0.456
                 'lts-rerooter? #t))
    (check-equal? (dict-ref (extract-test-hps legacy-hps) 'soft-pruning?) #f)
    (check-equal? (dict-ref (extract-test-hps legacy-hps) 'βw-depth) 0.456)
    (check-equal? (dict-ref (extract-test-hps legacy-hps) 'lts?) #t))

  ;; Missing domain-file should raise error
  (check-exn exn:fail? (λ () (extract-test-hps '())))

  ;; Test gui-domain-frame step synchronization hooks
  (let ()
    (define dummy-dom
      (gui-domain/kw (domain/kw #:state? integer?
                                #:n-actions 2
                                #:transition (λ (s a) (+ s a 1))
                                #:solved? (λ (s) (>= s 5)))
                     #:label "Dummy"
                     #:state->pict (λ (s) (blank 10 10))))
    (define current-step #f)
    (define &step (box #f))
    (define fr
      (gui-domain-frame dummy-dom 0
                        #:seq-dict `((act-seq . #(0 1 0)))
                        #:on-step-changed (λ (s) (set! current-step s))
                        #:set-step-box &step))
    (check-pred (is-a?/c frame%) fr)
    ;; Initial make-pict calls on-step-changed with 0
    (check-equal? current-step 0)
    (define go! (unbox &step))
    (check-pred procedure? go!)
    ;; Call step jumper
    (go! 2)
    (yield)
    (check-equal? current-step 2)
    (send fr show #f)))

