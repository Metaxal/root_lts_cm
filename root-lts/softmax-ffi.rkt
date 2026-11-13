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

(require ffi/unsafe
         ffi/unsafe/define
         racket/runtime-path)

(provide softmax
         ctxs_to_rows
         sum_rows
         add_to_rows
         cdb_predict_step)

(define-runtime-path libsoftmax "clib/libsoftmax.so")

;; Load the shared library
(define-ffi-definer define-softmax-lib (ffi-lib libsoftmax))

(define-softmax-lib softmax
  (_fun
   _pointer ; βmatrix (shared memory address)
   _long    ; n_rows — βmatrix may be larger than 4GB, so must be _long
   _long    ; n_cols
   _pointer ; row_indices (pointer to array of doubles from flvector)
   _int     ; num_indices = n-selected-rows
   _double  ; epsilon_mix
   _pointer ; output (pre-allocated vector of doubles)
   -> _int)) ; Return type: int (0 for success, non-zero for error)

(define-softmax-lib ctxs_to_rows
  (_fun
   _int     ; n_mutex_sets
   _pointer ; tables (pointer to array of fxhash_c_t structs)
   _pointer ; ctxs (pointer to array of doubles from flvector)
   _pointer ; rows (pointer to output array of doubles from flvector)
   -> _int)) ; Return type: int (n-selected-rows, or -1 on error)

(define-softmax-lib sum_rows
  (_fun
   _pointer ; vec (shared memory address of 1-col rerooter vector)
   _long    ; n_rows
   _pointer ; row_indices (pointer to array of doubles from flvector)
   _int     ; num_indices
   _pointer ; output (1-element flvector pointer)
   -> _int))

(define-softmax-lib add_to_rows
  (_fun
   _pointer ; vec (shared memory address of gradient vector)
   _long    ; n_rows
   _pointer ; row_indices (pointer to array of doubles from flvector)
   _int     ; num_indices
   _double  ; delta
   -> _int))

(define-softmax-lib cdb_predict_step
  (_fun
   _int     ; n_mutex_sets
   _pointer ; tables (pointer to array of fxhash_c_t structs)
   _pointer ; ctxs (flvector pointer)
   _pointer ; rows (flvector pointer)
   _pointer ; pi_matrix (shared memory address)
   _pointer ; w_vec (shared memory address)
   _long    ; n_rows
   _long    ; n_cols
   _double  ; epsilon_mix
   _int     ; compute_sum_beta (1 or 0)
   _pointer ; p_acts_out (flvector pointer)
   _pointer ; sum_beta_out (1-element flvector pointer)
   -> _int)) ; n_selected_rows (>= 0) or negative error code
