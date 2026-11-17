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

;; Explicit converter for `.rktd` experiment log files recorded on another machine,
;; user home directory, or repository checkout.
;;
;; Rewrites machine-specific paths in the `(state . init)` `'info` dictionary:
;;   - `domain-file`   -> relocated under `target-root-lts-dir` (must exist)
;;   - `problems-file` -> relocated under `target-xp-dir`
;;   - `test-file`     -> relocated under `target-xp-dir`
;;   - `cdb-in`        -> relocated under `target-xp-dir`
;;   - `cdb-out`       -> relocated under `target-xp-dir`
;;
;; Usage:
;;   racket -l- root-lts/relocate-log -o local.rktd foreign.rktd
;;   racket -l- root-lts/relocate-log --in-place run1.rktd run2.rktd
;;   racket -l- root-lts/relocate-log --in-place --xp-dir /path/to/xp_results run1.rktd

(require racket/cmdline
         racket/dict
         racket/file
         racket/list
         racket/path
         "assoc-logger.rkt"
         "domain.rkt"
         (only-in "misc.rkt" existing-file?)
         "xp-base.rkt"
         define2)

(provide relocate-domain-path
         relocate-xp-path
         relocate-info-dict
         relocate-log-dlist
         relocate-log-file!)

(define root-lts-elem   (string->path "root-lts"))
(define xp-results-elem (string->path "xp_results"))
(define xp-subdir-elems (map string->path '("problems" "cdbs" "logs")))

;; Returns candidate paths formed by replacing each occurrence of `anchor-elem` in `p`
;; with `target-base` (ordered from innermost occurrence to outermost).
(define (anchored-candidates #:! path-str #:! anchor-elem #:! target-base #:! keep-anchor?)
  (let loop ([parts (explode-path path-str)]
             [acc '()])
    (cond
      [(or (null? parts) (null? (cdr parts))) acc]
      [(equal? (car parts) anchor-elem)
       (define tail (if keep-anchor? parts (cdr parts)))
       (loop (cdr parts) (cons (apply build-path target-base tail) acc))]
      [else
       (loop (cdr parts) acc)])))

(define (existing-domain-main p)
  (cond
    [(file-exists? p) (simple-form-path p)]
    [(and (directory-exists? p) (file-exists? (build-path p "main.rkt")))
     (simple-form-path (build-path p "main.rkt"))]
    [else #f]))

(define (relocate-domain-path #:! path-str #:! target-root-lts-dir)
  (unless (path-string? path-str)
    (raise-argument-error 'relocate-domain-path "path-string?" path-str))
  (unless (path-string? target-root-lts-dir)
    (raise-argument-error 'relocate-domain-path "path-string?" target-root-lts-dir))
  (define cands
    (append
     (anchored-candidates #:path-str path-str
                          #:anchor-elem root-lts-elem
                          #:target-base target-root-lts-dir
                          #:keep-anchor? #false)
     (if (relative-path? path-str)
         (list (build-path target-root-lts-dir path-str))
         '())))
  (define resolved
    (for/or ([c (in-list cands)])
      (existing-domain-main c)))
  (unless resolved
    (error 'relocate-domain-path
           "Cannot relocate domain-file ~v to an existing domain under ~a"
           path-str
           target-root-lts-dir))
  (path->string resolved))

(define (relocate-xp-path #:! path-str #:! target-xp-dir #:! target-root-lts-dir)
  (cond
    [(not path-str) #f]
    [(not (path-string? path-str))
     (raise-argument-error 'relocate-xp-path "(or/c #f path-string?)" path-str)]
    [else
     (define xp-cands
       (anchored-candidates #:path-str path-str
                            #:anchor-elem xp-results-elem
                            #:target-base target-xp-dir
                            #:keep-anchor? #false))
     (define sub-cands
       (append-map
        (λ (sub-elem)
          (anchored-candidates #:path-str path-str
                               #:anchor-elem sub-elem
                               #:target-base target-xp-dir
                               #:keep-anchor? #true))
        xp-subdir-elems))
     (define repo-cands
       (anchored-candidates #:path-str path-str
                            #:anchor-elem root-lts-elem
                            #:target-base target-root-lts-dir
                            #:keep-anchor? #false))
     (define all-cands (append xp-cands sub-cands repo-cands))
     (when (null? all-cands)
       (error 'relocate-xp-path
              "Cannot determine how to relocate path ~v (expected 'xp_results', 'problems', 'cdbs', 'logs', or 'root-lts' component)"
              path-str))
     (define chosen
       (or (for/or ([c (in-list all-cands)])
             (and (file-exists? c) c))
           (first all-cands)))
     (path->string (simplify-path (path->complete-path chosen)))]))

(define xp-path-keys '(problems-file test-file cdb-in cdb-out))

(define (relocate-info-dict #:! info #:! target-root-lts-dir #:! target-xp-dir)
  (unless (dict? info)
    (raise-argument-error 'relocate-info-dict "dict?" info))
  (unless (dict-has-key? info 'domain-file)
    (error 'relocate-info-dict "Missing 'domain-file in log info dictionary"))
  (define new-domain
    (relocate-domain-path #:path-str (dict-ref info 'domain-file)
                          #:target-root-lts-dir target-root-lts-dir))
  (for/fold ([acc (dict-set info 'domain-file new-domain)])
            ([k (in-list xp-path-keys)])
    (unless (dict-has-key? acc k)
      (error 'relocate-info-dict "Missing required key '~a in log info dictionary" k))
    (dict-set acc k
              (relocate-xp-path #:path-str (dict-ref acc k)
                                #:target-xp-dir target-xp-dir
                                #:target-root-lts-dir target-root-lts-dir))))

(define (relocate-log-dlist #:! dlist #:! target-root-lts-dir #:! target-xp-dir)
  (define found-init? #f)
  (define updated
    (for/list ([entry (in-list dlist)])
      (cond
        [(and (dict? entry) (eq? (dict-ref entry 'state #f) 'init))
         (unless (dict-has-key? entry 'info)
           (error 'relocate-log-dlist "(state . init) entry is missing 'info dictionary"))
         (set! found-init? #t)
         (dict-set entry 'info
                   (relocate-info-dict #:info (dict-ref entry 'info)
                                       #:target-root-lts-dir target-root-lts-dir
                                       #:target-xp-dir target-xp-dir))]
        [else entry])))
  (unless found-init?
    (error 'relocate-log-dlist "No (state . init) entry found in log dlist"))
  updated)

(define (relocate-log-file! #:! in-file
                            #:! out-file
                            #:! overwrite?
                            #:! target-root-lts-dir
                            #:! target-xp-dir)
  (unless (existing-file? in-file)
    (error 'relocate-log-file! "Input log file does not exist: ~v" in-file))
  (unless (path-string? out-file)
    (raise-argument-error 'relocate-log-file! "path-string?" out-file))
  (when (and (not overwrite?) (file-exists? out-file))
    (error 'relocate-log-file! "Output file already exists (pass --in-place or choose a new -o path): ~a" out-file))
  (define dlist (log-file->dlist in-file))
  (define relocated
    (relocate-log-dlist #:dlist dlist
                        #:target-root-lts-dir target-root-lts-dir
                        #:target-xp-dir target-xp-dir))
  (define out-complete (path->complete-path out-file))
  (define out-parent (path-only out-complete))
  (make-directory* out-parent)
  (define tmp-out (make-temporary-file "relocate-log-~a.rktd" #f out-parent))
  (with-handlers ([(λ (_) #t)
                   (λ (e)
                     (when (file-exists? tmp-out) (delete-file tmp-out))
                     (raise e))])
    (with-output-to-file tmp-out
      #:exists 'truncate/replace
      (λ ()
        (for ([entry (in-list relocated)])
          (writeln entry))))
    (rename-file-or-directory tmp-out out-complete #true)))

(module+ main
  (define in-place? #f)
  (define out-path #f)
  (define target-xp-dir base-xp-dir)

  (define log-files
    (command-line
     #:program "relocate-log"
     #:once-each
     [("-i" "--in-place")
      "Rewrite input log file(s) in place"
      (set! in-place? #t)]
     [("-o" "--output") out
      "Output .rktd path (single input log only; must not already exist)"
      (set! out-path out)]
     [("--xp-dir") dir
      "Target xp_results directory (defaults to current output/xp_results dir)"
      (set! target-xp-dir dir)]
     #:args log-files
     log-files))

  (when (null? log-files)
    (error 'relocate-log "Expected at least one .rktd log file argument"))
  (when (and in-place? out-path)
    (error 'relocate-log "Cannot combine --in-place with --output"))
  (unless (or in-place? out-path)
    (error 'relocate-log "Specify either --in-place (-i) or --output (-o) <out.rktd>"))
  (when (and out-path (> (length log-files) 1))
    (error 'relocate-log "--output (-o) supports only a single input log file; use --in-place for multiple files"))
  (unless target-xp-dir
    (error 'relocate-log "No default xp_results directory configured; pass --xp-dir <dir>"))

  (for ([f (in-list log-files)])
    (define dst (if in-place? f out-path))
    (relocate-log-file! #:in-file f
                        #:out-file dst
                        #:overwrite? in-place?
                        #:target-root-lts-dir root-lts-dir
                        #:target-xp-dir target-xp-dir)
    (printf "Relocated ~a -> ~a\n" f dst)))

(module+ test
  (require rackunit)

  (check-equal?
   (relocate-domain-path #:path-str "/home/alice/root-lts/root-lts/domains/sokoban"
                         #:target-root-lts-dir root-lts-dir)
   (path->string (simple-form-path (build-path root-lts-dir "domains/sokoban/main.rkt"))))

  (check-exn
   exn:fail?
   (λ ()
     (relocate-domain-path #:path-str "/home/alice/root-lts/domains/nonexistent-domain"
                           #:target-root-lts-dir root-lts-dir)))

  (define tmp-dir (make-temporary-directory "relocate-log-test-~a"))
  (dynamic-wind
    void
    (λ ()
      (define xp-dir (build-path tmp-dir "xp_results"))
      (make-directory* (build-path xp-dir "cdbs"))
      (define local-cdb (build-path xp-dir "cdbs" "run1.cdb"))
      (display-to-file #"cdb" local-cdb #:exists 'replace)

      (check-false
       (relocate-xp-path #:path-str #f
                         #:target-xp-dir xp-dir
                         #:target-root-lts-dir root-lts-dir))
      (check-equal?
       (relocate-xp-path #:path-str "/mnt/remote/xp_results/problems/stp.rktd"
                         #:target-xp-dir xp-dir
                         #:target-root-lts-dir root-lts-dir)
       (path->string (simplify-path (build-path xp-dir "problems/stp.rktd"))))
      (check-equal?
       (relocate-xp-path #:path-str "/tmp/custom-out/cdbs/run1.cdb"
                         #:target-xp-dir xp-dir
                         #:target-root-lts-dir root-lts-dir)
       (path->string (simplify-path local-cdb)))
      (check-exn
       exn:fail?
       (λ ()
         (relocate-xp-path #:path-str "/completely/unrelated/file.rktd"
                           #:target-xp-dir xp-dir
                           #:target-root-lts-dir root-lts-dir)))

      (define in-log (build-path tmp-dir "foreign.rktd"))
      (define out-log (build-path tmp-dir "local.rktd"))
      (with-output-to-file in-log #:exists 'replace
        (λ ()
          (writeln '((state . init)
                     (info . ((domain-file . "/other/host/root-lts/domains/stp/main.rkt")
                              (problems-file . "/other/host/xp_results/problems/train.rktd")
                              (test-file . "/other/host/xp_results/problems/test.rktd")
                              (cdb-in . #f)
                              (cdb-out . "/tmp/custom-out/cdbs/run1.cdb")))))
          (writeln '((state . train) (optim-iter . 1)))))

      (relocate-log-file! #:in-file in-log
                          #:out-file out-log
                          #:overwrite? #false
                          #:target-root-lts-dir root-lts-dir
                          #:target-xp-dir xp-dir)
      ;; Refuses to overwrite when overwrite? is #false
      (check-exn
       exn:fail?
       (λ ()
         (relocate-log-file! #:in-file in-log
                             #:out-file out-log
                             #:overwrite? #false
                             #:target-root-lts-dir root-lts-dir
                             #:target-xp-dir xp-dir)))

      (define new-info (log-file-info out-log))
      (check-equal? (dict-ref new-info 'domain-file)
                    (path->string (simple-form-path (build-path root-lts-dir "domains/stp/main.rkt"))))
      (check-equal? (dict-ref new-info 'cdb-out)
                    (path->string (simplify-path local-cdb)))
      (check-equal? (length (log-file->dlist out-log)) 2))
    (λ ()
      (delete-directory/files tmp-dir #:must-exist? #f))))
