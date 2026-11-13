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

;; On-demand downloader for `.rktd` benchmark datasets hosted in
;; https://github.com/google-deepmind/levintreesearch_cm (commit 53354f0).

(require net/url
         racket/file
         racket/path
         racket/port
         define2)

(provide lts-cm-commit
         lts-cm-data-url
         current-download-timeout-seconds
         download-url-to-file!
         ensure-lts-cm-data-file)

(define lts-cm-commit "53354f0")

;; Timeout (in seconds) for establishing the HTTP connection and receiving headers.
;; Prevents silent multi-minute kernel TCP SYN hangs on airgapped/offline machines.
(define current-download-timeout-seconds (make-parameter 15))

(define (lts-cm-data-url domain-name filename)
  (format "https://raw.githubusercontent.com/google-deepmind/levintreesearch_cm/~a/lts-cm/domains/~a/data/~a"
          lts-cm-commit domain-name filename))

(define (check-http-200! headers url-str)
  (define m (regexp-match #rx"^HTTP/[0-9.]+ ([0-9]+)" headers))
  (unless m
    (error 'ensure-lts-cm-data-file
           "Malformed HTTP response header while downloading ~a: ~v"
           url-str headers))
  (define code (string->number (cadr m)))
  (unless (= code 200)
    (error 'ensure-lts-cm-data-file
           "HTTP ~a while downloading ~a"
           code url-str)))

;; Downloads `url-str` atomically into `dst`, checking HTTP 200 and non-empty payload.
(define (download-url-to-file! url-str dst)
  (make-directory* (path-only dst))
  (define tmp-file (make-temporary-file "rkttmp~a" #f (path-only dst)))
  (with-handlers ([exn:fail? (λ (e)
                               (when (file-exists? tmp-file)
                                 (delete-file tmp-file))
                               (raise e))])
    (printf "Downloading ~a ...\n" url-str)
    (flush-output)
    (define timeout-s (current-download-timeout-seconds))
    (define cust (make-custodian))
    (dynamic-wind
      void
      (λ ()
        (define res-box (box #f))
        (define exn-box (box #f))
        (define thd
          (parameterize ([current-custodian cust])
            (thread
             (λ ()
               (with-handlers ([exn:fail? (λ (e) (set-box! exn-box e))])
                 (define-values (in headers)
                   (get-pure-port/headers (string->url url-str)
                                          #:redirections 5
                                          #:status? #t))
                 (set-box! res-box (cons in headers)))))))
        (unless (sync/timeout timeout-s thd)
          (error 'download-url-to-file!
                 "Timed out after ~as connecting to ~a (no internet access? Expected local file at ~a)"
                 timeout-s url-str dst))
        (when (unbox exn-box)
          (raise (unbox exn-box)))
        (define in+headers (unbox res-box))
        (define in (car in+headers))
        (define headers (cdr in+headers))
        (check-http-200! headers url-str)
        (call-with-output-file tmp-file
          #:exists 'truncate/replace
          (λ (out) (copy-port in out))))
      (λ () (custodian-shutdown-all cust)))
    (when (zero? (file-size tmp-file))
      (error 'ensure-lts-cm-data-file "Downloaded file is empty: ~a" url-str))
    (rename-file-or-directory tmp-file dst #t))
  dst)

;; Ensures `dst-dir/<domain-name>/<filename>` exists locally, downloading it
;; from `google-deepmind/levintreesearch_cm` on first use.
(define (ensure-lts-cm-data-file dst-dir domain-name filename)
  (define dst (build-path dst-dir domain-name filename))
  (unless (file-exists? dst)
    (download-url-to-file! (lts-cm-data-url domain-name filename) dst))
  dst)

(module+ test
  (require rackunit
           racket/tcp
           "misc.rkt")

  (check-equal?
   (lts-cm-data-url "stp" "puzzles-test-1000.rktd")
   "https://raw.githubusercontent.com/google-deepmind/levintreesearch_cm/53354f0/lts-cm/domains/stp/data/puzzles-test-1000.rktd")

  (define (serve-once status-line body)
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_lh port _rh _rp) (tcp-addresses listener #t))
    (thread
     (λ ()
       (define-values (in out) (tcp-accept listener))
       (let loop ()
         (define l (read-line in 'any))
         (unless (or (eof-object? l) (equal? l "")) (loop)))
       (fprintf out "~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n~a"
                status-line (bytes-length body) body)
       (flush-output out)
       (close-input-port in)
       (close-output-port out)
       (tcp-close listener)))
    (format "http://127.0.0.1:~a/data.rktd" port))

  (define tmp-dir (make-temporary-directory "root-lts-data-test-~a"))
  (dynamic-wind
    void
    (λ ()
      ;; 200 OK writes file atomically
      (define ok-dst (build-path tmp-dir "ok.rktd"))
      (silent (download-url-to-file! (serve-once "HTTP/1.1 200 OK" #"((1 2 3))") ok-dst))
      (check-equal? (file->value ok-dst) '((1 2 3)))

      ;; 404 raises error and leaves no partial file
      (define err-dst (build-path tmp-dir "err404.rktd"))
      (check-exn exn:fail?
                 (λ () (silent (download-url-to-file! (serve-once "HTTP/1.1 404 Not Found" #"nope") err-dst))))
      (check-false (file-exists? err-dst))

      ;; Empty 200 OK raises error and leaves no empty file
      (define empty-dst (build-path tmp-dir "empty.rktd"))
      (check-exn exn:fail?
                 (λ () (silent (download-url-to-file! (serve-once "HTTP/1.1 200 OK" #"") empty-dst))))
      (check-false (file-exists? empty-dst))

      ;; Unresponsive server raises clear timeout error and leaves no partial file
      (define hang-listener (tcp-listen 0 4 #t "127.0.0.1"))
      (define-values (_hlh hang-port _hrh _hrp) (tcp-addresses hang-listener #t))
      (define hang-url (format "http://127.0.0.1:~a/hang.rktd" hang-port))
      (define hang-dst (build-path tmp-dir "hang.rktd"))
      (dynamic-wind
        void
        (λ ()
          (parameterize ([current-download-timeout-seconds 0.1])
            (check-exn #rx"Timed out after 0.1s"
                       (λ () (silent (download-url-to-file! hang-url hang-dst)))))
          (check-false (file-exists? hang-dst)))
        (λ () (tcp-close hang-listener))))
    (λ ()
      (delete-directory/files tmp-dir #:must-exist? #f))))
