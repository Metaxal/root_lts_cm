/* Copyright 2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License. */

#include <stdint.h>
#include <stdio.h>
#include <math.h>
#include <string.h>

// Numerically stable softmax with uniform action mixing over selected context rows.
int softmax(double *beta_matrix,
            long n_rows,
            long n_cols,
            const double *row_indices,
            int num_indices,
            double epsilon_mix,
            double *output) {
    if (output == NULL || (num_indices > 0 && (beta_matrix == NULL || row_indices == NULL))) {
        fprintf(stderr, "Error: Null pointer argument\n");
        return 1;
    }

    if (n_cols <= 0 || num_indices <= 0 || n_rows <= 0) {
        fprintf(stderr, "Error: Invalid dimensions or number of indices (n_rows=%ld, n_cols=%ld, num_indices=%d)\n",
                n_rows, n_cols, num_indices);
        return 1;
    }

    memset(output, 0, n_cols * sizeof(double));
    for (int row = 0; row < num_indices; ++row) {
        long r = (long)row_indices[row];
        if (r < 0 || r >= n_rows) {
            fprintf(stderr, "Error: row index %ld out of bounds [0, %ld)\n", r, n_rows);
            return 1;
        }
        double *pin = beta_matrix + r * n_cols;
        double *pout = output;
        for (int col = 0; col < n_cols; ++col) {
            (*pout++) += (*pin++);
        }
    }

    double max_beta_col = -INFINITY;
    for (int col = 0; col < n_cols; ++col) {
        double elt = output[col];
        if (!isfinite(elt)) {
            fprintf(stderr, "Error: non-finite element at col %d (%f) in softmax\n", col, elt);
            return 2;
        }
        if (elt > max_beta_col) {
            max_beta_col = elt;
        }
    }

    if (!isfinite(max_beta_col)) {
        fprintf(stderr, "Error: max_beta_col is non-finite (%f) in softmax\n", max_beta_col);
        return 2;
    }

    // Subtract the maximum from each element, take the exponential,
    // and calculate the normalizer at the same time.
    double Z = 0.;
    for (int col = 0; col < n_cols; ++col) {
        double theta = exp(output[col] - max_beta_col);
        Z += theta;
        output[col] = theta;
    }
    if(!isfinite(Z) || Z <= 0.) {
        fprintf(stderr, "Error: invalid normalizer Z = %f in softmax\n", Z);
        return 3;
    }

    // Normalize the output array and apply uniform epsilon-mixing if requested.
    if (epsilon_mix > 0.) {
        double eps_over_n = epsilon_mix / (double)n_cols;
        double one_minus_eps_over_Z = (1. - epsilon_mix) / Z;
        for (int col = 0; col < n_cols; ++col) {
            output[col] = eps_over_n + one_minus_eps_over_Z * output[col];
        }
    } else {
        for (int col = 0; col < n_cols; ++col) {
            output[col] /= Z;
        }
    }

    return 0; // Indicate success
}

typedef struct {
    int64_t seed;
    int64_t w_m;
    int64_t code_mask;
    int64_t kv_mask;
    const int64_t *kvs;
} fxhash_c_t;

// Looks up each context integer (transmitted as double via flvector) in its
// corresponding shm-fxhash table and writes the found row indices into rows.
// Returns the number of rows added (or -1 on invalid arguments).
int ctxs_to_rows(int n_mutex_sets,
                 const fxhash_c_t *tables,
                 const double *ctxs,
                 double *rows) {
    if (n_mutex_sets < 0 || (n_mutex_sets > 0 && (tables == NULL || ctxs == NULL || rows == NULL))) {
        fprintf(stderr, "Error: Invalid arguments to ctxs_to_rows (n_mutex_sets=%d)\n", n_mutex_sets);
        return -1;
    }
    int n_rows = 0;
    for (int i = 0; i < n_mutex_sets; ++i) {
        if (i + 8 < n_mutex_sets) {
            int64_t kn = (int64_t)ctxs[i + 8];
            const fxhash_c_t *tn = &tables[i + 8];
            uint64_t prodn = (uint64_t)tn->seed * (uint64_t)kn;
            int64_t coden = (int64_t)(prodn >> tn->w_m) & tn->code_mask;
#if defined(__GNUC__) || defined(__clang__)
            __builtin_prefetch(&tn->kvs[coden << 1], 0, 1);
#endif
        }
        int64_t k = (int64_t)ctxs[i];
        const fxhash_c_t *t = &tables[i];
        uint64_t prod = (uint64_t)t->seed * (uint64_t)k;
        int64_t code = (int64_t)(prod >> t->w_m) & t->code_mask;
        int64_t idx = code << 1;
        const int64_t *kvs = t->kvs;
        int64_t kv_mask = t->kv_mask;
        for (;;) {
            int64_t k2 = kvs[idx];
            if (k2 == k) {
                rows[n_rows++] = (double)kvs[idx + 1];
                break;
            }
            if (k2 == -1) {
                break;
            }
            idx = (idx + 2) & kv_mask;
        }
    }
    return n_rows;
}

// Sums vec[(long)row_indices[i]] for i in [0, num_indices) into output[0].
int sum_rows(const double *vec,
             long n_rows,
             const double *row_indices,
             int num_indices,
             double *output) {
    if (output == NULL || num_indices < 0 ||
        (num_indices > 0 && (vec == NULL || row_indices == NULL || n_rows <= 0))) {
        fprintf(stderr, "Error: Invalid arguments to sum_rows (n_rows=%ld, num_indices=%d)\n",
                n_rows, num_indices);
        return 1;
    }
    double sum = 0.;
    for (int i = 0; i < num_indices; ++i) {
        long r = (long)row_indices[i];
        if (r < 0 || r >= n_rows) {
            fprintf(stderr, "Error: row index %ld out of bounds [0, %ld) in sum_rows\n", r, n_rows);
            return 1;
        }
        sum += vec[r];
    }
    output[0] = sum;
    return 0;
}

// Adds delta to vec[(long)row_indices[i]] for i in [0, num_indices).
int add_to_rows(double *vec,
                long n_rows,
                const double *row_indices,
                int num_indices,
                double delta) {
    if (num_indices < 0 ||
        (num_indices > 0 && (vec == NULL || row_indices == NULL || n_rows <= 0))) {
        fprintf(stderr, "Error: Invalid arguments to add_to_rows (n_rows=%ld, num_indices=%d)\n",
                n_rows, num_indices);
        return 1;
    }
    for (int i = 0; i < num_indices; ++i) {
        long r = (long)row_indices[i];
        if (r < 0 || r >= n_rows) {
            fprintf(stderr, "Error: row index %ld out of bounds [0, %ld) in add_to_rows\n", r, n_rows);
            return 1;
        }
        vec[r] += delta;
    }
    return 0;
}

// Combined CDB prediction step: ctxs_to_rows + policy softmax + rerooter sum_rows.
// Returns n_selected_rows (>= 0) on success, or a negative error code on failure.
int cdb_predict_step(int n_mutex_sets,
                     const fxhash_c_t *tables,
                     const double *ctxs,
                     double *rows,
                     double *pi_matrix,
                     const double *w_vec,
                     long n_rows,
                     long n_cols,
                     double epsilon_mix,
                     int compute_sum_beta,
                     double *p_acts_out,
                     double *sum_beta_out) {
    if (sum_beta_out == NULL) {
        fprintf(stderr, "Error: sum_beta_out is NULL in cdb_predict_step\n");
        return -1;
    }
    int n_sel = ctxs_to_rows(n_mutex_sets, tables, ctxs, rows);
    if (n_sel < 0) {
        return -1;
    }
    if (n_sel > 0) {
        int rc = softmax(pi_matrix, n_rows, n_cols, rows, n_sel, epsilon_mix, p_acts_out);
        if (rc != 0) {
            return -10 - rc;
        }
        if (compute_sum_beta) {
            int rc2 = sum_rows(w_vec, n_rows, rows, n_sel, sum_beta_out);
            if (rc2 != 0) {
                return -20 - rc2;
            }
        } else {
            sum_beta_out[0] = 0.;
        }
    } else {
        sum_beta_out[0] = 0.;
    }
    return n_sel;
}

