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

;; Source hygiene checker and whitespace fixer for open-source exports.
;;
;; Verifies (and with `--fix`, repairs whitespace/EOF newlines in) all source and
;; documentation files across the repository:
;;   1. Terminating newline (`\n`) at EOF
;;   2. No trailing spaces or tabs at end of lines
;;   3. No tab characters outside `Makefile`s
;;   4. Apache 2.0 license header in `.rkt`, `.scrbl`, `.c`, `.h`, `.sh`, and `Makefile`s
;;
;; Usage:
;;   racket root-lts/tests/check-source-hygiene.rkt          # check only (exits 1 on issues)
;;   racket root-lts/tests/check-source-hygiene.rkt --fix    # strip trailing spaces & add EOF \n
;;   make fix-whitespace                                     # convenience Makefile target

(require racket/cmdline
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         define2)

(provide collect-repo-text-files
         fix-source-whitespace!
         find-source-hygiene-errors)

(define-runtime-path here ".")
(define repo-root (simplify-path (build-path here ".." "..")))

(define text-extensions
  '(#".rkt" #".scrbl" #".c" #".h" #".sh" #".md"))

(define license-required-extensions
  '(#".rkt" #".scrbl" #".c" #".h" #".sh"))

(define (makefile-path? p)
  (equal? (path->string (file-name-from-path p)) "Makefile"))

(define (checked-text-file? p)
  (or (makefile-path? p)
      (equal? (path->string (file-name-from-path p)) ".gitignore")
      (member (path-get-extension p) text-extensions)))

(define (requires-license-header? p)
  (or (makefile-path? p)
      (member (path-get-extension p) license-required-extensions)))

(define excluded-dir-names
  '(".git" "compiled" "xp_results"))

(define (in-git-repo? dir)
  (let loop ([p (simplify-path (path->complete-path dir))])
    (define git-path (build-path p ".git"))
    (cond
      [(or (directory-exists? git-path) (file-exists? git-path)) #t]
      [else
       (define-values (parent _name _dir?) (split-path p))
       (and (path? parent) (loop parent))])))

(define (collect-git-tracked-text-files root-dir)
  (define git-exe (find-executable-path "git"))
  (unless git-exe
    (error 'collect-repo-text-files "git executable not found while inside a git repository"))
  (define ok? #f)
  (define out-bytes
    (with-output-to-bytes
      (λ ()
        (set! ok?
              (system* git-exe "-C" (path->string (simplify-path root-dir)) "ls-files" "-z")))))
  (unless ok?
    (error 'collect-repo-text-files "git ls-files failed in ~a" root-dir))
  (for/list ([rel-bstr (in-list (regexp-split #rx#"\0" out-bytes))]
             #:when (> (bytes-length rel-bstr) 0)
             [full (in-value (build-path root-dir (bytes->path rel-bstr)))]
             #:when (and (file-exists? full) (checked-text-file? full)))
    full))

(define (collect-dir-files dir)
  (for/fold ([acc '()])
            ([entry (in-list (sort (directory-list dir #:build? #t) path<?))])
    (define name (path->string (file-name-from-path entry)))
    (cond
      [(directory-exists? entry)
       (if (member name excluded-dir-names)
           acc
           (append acc (collect-dir-files entry)))]
      [(and (file-exists? entry) (checked-text-file? entry))
       (append acc (list entry))]
      [else acc])))

(define (collect-repo-text-files root-dir)
  (cond
    [(in-git-repo? root-dir)
     (collect-git-tracked-text-files root-dir)]
    [else
     (define subdirs '("assert2" "progress-bar" "shm" "root-lts"))
     (define root-files
       (for/list ([entry (in-list (sort (directory-list root-dir #:build? #t) path<?))]
                  #:when (and (file-exists? entry) (checked-text-file? entry)))
         entry))
     (append
      root-files
      (append-map
       (λ (sub)
         (define d (build-path root-dir sub))
         (if (directory-exists? d) (collect-dir-files d) '()))
       subdirs))]))

(define (strip-line-trailing-ws s)
  (regexp-replace #px"[ \t\r]+$" s ""))

(define (fix-source-whitespace! files)
  (for/list ([f (in-list files)]
             #:when (let* ([raw (file->bytes f)]
                           [txt (bytes->string/utf-8 raw)]
                           [lines (map strip-line-trailing-ws (string-split txt "\n" #:trim? #f))]
                           ;; Drop trailing empty element from final `\n` if present, then re-terminate
                           [body-lines (if (and (pair? lines) (string=? (last lines) ""))
                                           (drop-right lines 1)
                                           lines)]
                           [fixed (bytes-append
                                   (string->bytes/utf-8 (string-join body-lines "\n"))
                                   #"\n")])
                      (and (not (bytes=? raw fixed))
                           (begin
                             (display-to-file fixed f #:exists 'truncate/replace)
                             #t))))
    f))

(define (find-source-hygiene-errors root-dir files)
  (define errors '())
  (define (add-err! msg)
    (set! errors (cons msg errors)))
  (for ([f (in-list files)])
    (define rel (path->string (find-relative-path root-dir f)))
    (define raw (file->bytes f))
    (define txt (bytes->string/utf-8 raw))
    (when (and (> (bytes-length raw) 0)
               (not (= (bytes-ref raw (sub1 (bytes-length raw)))
                       (char->integer #\newline))))
      (add-err! (format "~a: missing terminating newline at EOF" rel)))
    (define lines (string-split txt "\n" #:trim? #f))
    (define content-lines
      (if (and (pair? lines) (string=? (last lines) ""))
          (drop-right lines 1)
          lines))
    (for ([line (in-list content-lines)]
          [line-no (in-naturals 1)])
      (when (regexp-match? #px"[ \t\r]+$" line)
        (add-err! (format "~a:~a: trailing whitespace" rel line-no)))
      (when (and (not (makefile-path? f))
                 (string-contains? line "\t"))
        (add-err! (format "~a:~a: tab character outside Makefile" rel line-no))))
    (when (and (requires-license-header? f)
               (not (string-contains? txt "Licensed under the Apache License, Version 2.0")))
      (add-err! (format "~a: missing Apache 2.0 license header" rel))))
  (reverse errors))

(module+ test
  (require rackunit)
  (define files (collect-repo-text-files repo-root))
  (check-true (> (length files) 100))
  (check-equal? (find-source-hygiene-errors repo-root files) '()))

(module+ main
  (define fix? #f)
  (command-line
   #:program "check-source-hygiene"
   #:once-each
   [("--fix") "Strip trailing whitespace and ensure terminating EOF newlines"
              (set! fix? #t)])
  (define files (collect-repo-text-files repo-root))
  (when fix?
    (define updated (fix-source-whitespace! files))
    (printf "Updated ~a file(s).\n" (length updated)))
  (define errs (find-source-hygiene-errors repo-root files))
  (unless (null? errs)
    (for ([e (in-list errs)])
      (eprintf "ERROR: ~a\n" e))
    (exit 1))
  (printf "Source hygiene check passed (~a files).\n" (length files)))
