#lang racket
(require "../search-and-learn-server.rkt"
         global)


(module+ test
  (require rackunit)
  (with-globals ([*pruning?* #true]
                 [*soft-pruning?* #false])
    (server-command-line #:argv #("--soft-pruning"))
    (check-true (*soft-pruning?*))
    (check-false (*pruning?*)))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0]
                 [*expansions-power* default-root-lts-expansions-power])
    (server-command-line #:argv #())
    (check-false (*lts?*))
    (check-equal? (*policy-η0*) 2.0)
    (check-equal? (*expansions-power*) 1.0)
    (check-equal? (*βw-depth-init*) 2.0)
    (check-equal? (*βw-depth-η0*) 0.03))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0]
                 [*expansions-power* default-root-lts-expansions-power])
    (server-command-line #:argv #("--lts"))
    (check-true (*lts?*))
    (check-equal? (*policy-η0*) 8.0)
    (check-equal? (*expansions-power*) 0.0))
  (with-globals ([*lts?* #false]
                 [*policy-η0* default-root-lts-policy-η0]
                 [*expansions-power* default-root-lts-expansions-power])
    (server-command-line #:argv #("--lts-rerooter"))
    (check-true (*lts?*))
    (check-equal? (*policy-η0*) 8.0)
    (check-equal? (*expansions-power*) 0.0))
  (for ([flag (in-list '("--policy-η0" "--policy-eta0" "--πη"))])
    (with-globals ([*lts?* #false]
                   [*policy-η0* default-root-lts-policy-η0]
                   [*expansions-power* default-root-lts-expansions-power])
      (server-command-line #:argv (vector "--lts" flag "3.5"))
      (check-true (*lts?*))
      (check-equal? (*policy-η0*) 3.5)
      (check-equal? (*expansions-power*) 0.0)))
  (for ([flag (in-list '("--expansions-power" "--γ" "--gamma"))])
    (with-globals ([*lts?* #false]
                   [*policy-η0* default-root-lts-policy-η0]
                   [*expansions-power* default-root-lts-expansions-power])
      (server-command-line #:argv (vector "--lts" flag "0.5"))
      (check-true (*lts?*))
      (check-equal? (*policy-η0*) 8.0)
      (check-equal? (*expansions-power*) 0.5)))
  (with-globals ([*pruning?* #true]
                 [*soft-pruning?* #false])
    (check-exn exn:fail?
               (λ () (server-command-line #:argv #("--soft-pruning" "--pruning")))))
  (check-exn exn:fail? (λ () (cli-flag-value '("--log") #("--log"))))
  (check-false (resolve-log-path #f))
  (check-exn exn:fail:contract? (λ () (resolve-log-path "")))
  (check-exn exn:fail:contract? (λ () (resolve-log-path 123)))
  ;; --log on a log with no CDB or nonexistent CDB must error unless --cdb is passed:
  (let ([tmp-log (make-temporary-file "server-cmd-test-~a.rktd")]
        [tmp-cdb (make-temporary-file "server-cmd-test-~a.cdb")])
    (dynamic-wind
      void
      (λ ()
        (with-output-to-file tmp-log #:exists 'replace
          (λ ()
            (writeln `((state . init)
                       (info . ((domain-file . "domains/stp/main.rkt")
                                (collect-contexts-id . collect-contexts)
                                (max-visits . 100)
                                (max-visits-test . 200)
                                (visits-slack-factor-test . 1.0)
                                (policy-ε-mix . 0.001)
                                (wt-robust? . #t)
                                (βw-depth . 0.5)
                                (lts? . #f)
                                (pruning? . #t)
                                (soft-pruning? . #f)
                                (test-only? . #f)
                                (cdb-in . #f)
                                (cdb-out . #f)
                                (test-file . #f)
                                (problems-file . #f)))))))
        (with-globals ([*cdb* #f] [*test-from* #f] [*test-only?* #f])
          (check-exn #rx"no recorded CDB file"
                     (λ () (server-command-line #:argv (vector "--log" (path->string tmp-log))))))
        (with-globals ([*cdb* #f] [*test-from* #f] [*test-only?* #f])
          (server-command-line #:argv (vector "--log" (path->string tmp-log)
                                              "--cdb" (path->string tmp-cdb)))
          (check-equal? (*cdb*) (path->string tmp-cdb))))
      (λ ()
        (when (file-exists? tmp-log) (delete-file tmp-log))
        (when (file-exists? tmp-cdb) (delete-file tmp-cdb))))))


