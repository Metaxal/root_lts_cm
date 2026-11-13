# Modules Adapted from `levintreesearch_cm`

The modules in this directory (as well as the base domain mechanics and `pict.rkt`
renderers for `rubiks-cube`, `sokoban`, `stp`, and `witness` under `../domains/`)
are adapted from [`google-deepmind/levintreesearch_cm`](https://github.com/google-deepmind/levintreesearch_cm)
(commit `53354f0`, Apache License 2.0, Copyright 2023 DeepMind Technologies Limited).

They are vendored directly into `root-lts` so that `raco pkg install` does not need
to download the ~110 MB of benchmark `.rktd` datasets bundled in `levintreesearch_cm`.

## Summary of Changes from Upstream

- **`misc.rkt`**: Replaced the inline `assert` macro with a re-export of `assert2`.
- **`data.rkt`**: Added `ensure-lts-cm-data-file` to download `.rktd` problem sets
  from `google-deepmind/levintreesearch_cm` (`53354f0`) on demand into `xp_results/problems/`.
- **`../domains/{rubiks-cube,sokoban,stp,witness}/`**: Merged domain state mechanics and
  `pict.rkt` directly into `root-lts/domains/`, removing unused `lts-cm/bfs` and
  `lts-cm/worker` plumbing while replacing `collect-contexts` with fast unrolled implementations.
