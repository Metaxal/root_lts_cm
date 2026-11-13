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
         racket/path
         racket/system)

(provide pre-installer)

(define (find-c-compiler)
  (define env-cc (getenv "CC"))
  (cond
    [(and env-cc (not (string=? env-cc "")))
     (or (find-executable-path env-cc)
         (error 'root-lts-pre-installer "CC=~a not found on PATH" env-cc))]
    [else
     (or (find-executable-path "cc")
         (find-executable-path "gcc")
         (find-executable-path "clang")
         (error 'root-lts-pre-installer
                "No C compiler ('cc', 'gcc', or 'clang') found on PATH to build clib/libsoftmax.so"))]))

(define (up-to-date? src dst)
  (and (file-exists? dst)
       (>= (file-or-directory-modify-seconds dst)
           (file-or-directory-modify-seconds src))))

(define (pre-installer _collections-top-path collection-path [_user-specific? #t] [_no-main? #f])
  (define clib-dir (build-path collection-path "clib"))
  (define src (build-path clib-dir "softmax.c"))
  (define dst (build-path clib-dir "libsoftmax.so"))
  (unless (file-exists? src)
    (error 'root-lts-pre-installer "Missing C source file: ~a" src))
  (unless (up-to-date? src dst)
    (define cc (find-c-compiler))
    (define tmp
      (build-path clib-dir
                  (format "libsoftmax.so.tmp.~a" (abs (eq-hash-code (current-thread))))))
    (define arch-flags
      (if (eq? (system-type 'arch) 'x86_64)
          '("-march=native")
          '()))
    (define args
      (append (list "-fPIC" "-O3")
              arch-flags
              (list "-Wall" "-shared" "-o" (path->string tmp) (path->string src) "-lm")))
    (printf "Building ~a with ~a ...\n" dst cc)
    (define ok? (apply system* cc args))
    (unless ok?
      (when (file-exists? tmp) (delete-file tmp))
      (error 'root-lts-pre-installer "Failed to compile ~a" src))
    (rename-file-or-directory tmp dst #true)))
