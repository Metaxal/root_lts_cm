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

(require rackunit
         racket/file
         racket/flonum
         racket/fixnum
         racket/set
         ffi/unsafe
         "../fasl.rkt"
         "../shm-fxhash.rkt")

(module+ test
  (struct pref (a b c) #:prefab)

  (test-case "basic fasl serialization and deserialization"
    (let ()
      (define obj
        (list #false #true '() (void) eof
              (vector
               113 177 -12346 (- (expt 2 33)) (log 2)
               "something"
               'something-else)
              (make-bytes 1000 3) ; longer than 255
              (pref '(me . you)
                    (flvector 1.234 -2.e10)
                    (pref 'a '#:akeyword (fxvector -2 0 3 0 12343425)))))

      (define len (mem-write obj))
      (define ptr (malloc len 'raw))
      (mem-write obj ptr len)
      (define obj2 (mem-read ptr))
      (check-equal? obj obj2)
      (free ptr)))

  (test-case "shm-fxhash serialization and deserialization"
    (let ()
      (define keys '(0 1 2 3 4))
      (define vals '(1974 1973 1977 1975 1972))
      (define fxh (make-shm-fxhash (map cons keys vals)))

      ;; Serialize the shm-fxhash
      (define len (mem-write fxh))
      (define ptr (malloc len 'raw))
      (mem-write fxh ptr len)

      ;; Deserialize into a new shm-fxhash
      (define fxh2 (mem-read ptr))
      (check-true (shm-fxhash? fxh2))
      (check set=? (shm-fxhash-keys fxh2) '(0 1 2 3 4))
      (check set=? (shm-fxhash-values fxh2) '(1974 1973 1977 1975 1972))

      (free ptr)
      (close-shm-fxhash fxh)
      (close-shm-fxhash fxh2)))

  (test-case "fast-save and fast-load roundtrip and empty-file error"
    (define tmp (make-temporary-file "fasl-test-~a.bin"))
    (dynamic-wind
     void
     (λ ()
       ;; Empty file created by make-temporary-file must raise a clear error
       (check-exn #rx"empty file" (λ () (fast-load tmp)))
       (define payload (list 42 "hello" (flvector 1.5 -2.5)))
       (fast-save payload tmp #:exists 'truncate/replace)
       (check-equal? (fast-load tmp) payload))
     (λ ()
       (when (file-exists? tmp)
         (delete-file tmp)))))
  )
