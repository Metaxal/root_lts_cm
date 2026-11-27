# Root-LTS (√LTS)

[![License](https://img.shields.io/badge/License-Apache_2.0-blue.svg)](LICENSE)
[![Paper](https://img.shields.io/badge/arXiv-2412.05196-b31b1b.svg)](https://arxiv.org/abs/2412.05196)

**Root-LTS (√LTS)** is an efficient search-and-learning algorithm for deterministic combinatorial environments based on Levin Tree Search with Context Models (LTS+CM).

With little prior domain-specific knowledge, √LTS bootstraps on a dataset of problems _without_ being given the solutions. After bootstrapping, it is tested on a held-out dataset that is usually harder than the training set.

√LTS improves upon LTS by learning a **rerooter** aside from the policy.
The rerooter balances the search time dynamically between the branches of the search tree, allowing it to focus the search below promising nodes.
It can be orders of magnitude faster than LTS.

For theoretical foundations and empirical evaluations, see the paper:

> **Exponential Speedups by Rerooting Levin Tree Search**\
> Laurent Orseau, Marcus Hutter, and Levi H. S. Lelis\
> [arXiv:2412.05196 [cs.AI]](https://arxiv.org/abs/2412.05196)

---

## Benchmark Domains

The repository provides full domain definitions, data generators, and experiment runners for:

- **Sliding-Tile Puzzle (STP)**: 5×5, 6×6, and 7×7 puzzles
- **Sokoban / Boxoban**: Standard 50k dataset and Boxoban Hard benchmarks
- **Rubik's Cube**: 3×3×3 Rubik's Cube and 4×4×4 Rubik's Revenge
- **The Witness**: Procedurally generated path/maze puzzles
- **Lights Out**: 7×7 (fully observable)
- **POLO-19**: Lights Out 19×19 with only a local vision window of 5×5
- **Grid TSP**: 12-city traveling salesperson problem instances

---

## Installation

1. **Install [Racket](https://download.racket-lang.org/) ≥ 8.16** (CS variant, Apache-2.0/MIT) and ensure a C compiler (`cc`, `gcc`, or `clang`) and `make` are available (Linux or macOS; uses POSIX shared memory via `shm_open` / `mmap`):
   - *Linux*: Download the installer from <https://download.racket-lang.org/>, then in a terminal run `sudo sh racket-*.sh`, reply `y` to the first prompt (Unix-style distribution), and press Enter for the remaining defaults.
   - *macOS*: After installing, [add Racket's `bin` directory to your `PATH`](https://github.com/racket/racket/wiki/Configure-Command-Line-for-Racket) so `racket` and `raco` are available on the command line.
   - Verify with `racket -v` that the version is at least `8.16`.

<!-- Uncomment once assert2, progress-bar, shm, and root-lts are registered on pkgs.racket-lang.org:
### Option 1: Install via Racket Package Catalog (Recommended)

```bash
raco pkg install --auto --update-deps root-lts
```

### Option 2: Install from a Local Clone
-->

2. **Clone and install `root-lts`** (links the local packages, installs any missing Racket dependencies, and compiles the C helper `root-lts/clib/libsoftmax.so`):
   ```bash
   git clone https://github.com/google/root_lts_cm.git
   cd root_lts_cm
   make install
   ```

---

## Running Experiments

Datasets are automatically generated or downloaded into `./xp_results/` on first run.

### Quick Start (`@3k` Data-Efficiency Benchmarks)

Start with the small-dataset (`3,000` training problems) scripts, which finish in **1–2 minutes** on a 64-worker machine (~5–15 minutes on an 8-core laptop):

```bash
# Rubik's Cube (3x3x3) from 3,000 scrambles -- solves 100% of 1,000 scrambled test cubes (~2 min on 64 workers):
racket -l- root-lts/xps/rubiks-cube-3k

# Boxoban from 3,000 training levels (~1 min on 64 workers):
racket -l- root-lts/xps/boxoban-3k

# Sliding-Tile Puzzle (5x5) from 3,000 scrambles (~1 min on 64 workers):
racket -l- root-lts/xps/stp5x5-3k
```

Pass `--lts` to any script to run the baseline online Levin Tree Search algorithm without rerooting (e.g., `racket -l- root-lts/xps/rubiks-cube-3k --lts`).

### Full Paper Benchmarks

```bash
# Standard benchmarks (~5-15 min each on 64 workers; ~25-40 min for stp6x6 & boxoban-hard; ~1.5h for stp7x7):
racket -l- root-lts/xps/boxoban
racket -l- root-lts/xps/boxoban-hard
racket -l- root-lts/xps/witness
racket -l- root-lts/xps/stp5x5
racket -l- root-lts/xps/stp5x5-orig
racket -l- root-lts/xps/stp6x6
racket -l- root-lts/xps/stp7x7
# Pass `--test deepcubea` (or `deepcubea200` / `deepcubea500`) to any STP runner to auto-download
# and evaluate on the DeepCubeA test sets (sizes 4x4, 5x5, 6x6, 7x7).
racket -l- root-lts/xps/rubiks-cube
racket -l- root-lts/xps/lights-out7x7

# Length generalization (short training scrambles -> full test scrambles):
racket -l- root-lts/xps/stp5x5-L40          # ~1 min on 64 workers
racket -l- root-lts/xps/rubiks-cube-L10     # ~2 min on 64 workers
racket -l- root-lts/xps/rubiks-revenge      # 4x4x4 (~17-48h depending on core count; see also rubiks-revenge-prime-offsets)

# Partially Observable Lights Out 19x19 (POLO-19, ~1.5h on 64 workers; defaults to √LTS soft pruning):
racket -l- root-lts/xps/polo19
# Other POLO-19 presets: root-lts-local-pruning | lts-local-pruning | root-lts-no-pruning | lts-no-pruning
racket -l- root-lts/xps/polo19 --algo root-lts-local-pruning

# Grid TSP (~3 min on 64 workers):
racket -l- root-lts/xps/tsp
```

### Parallelism (`--n-workers`)

By default, experiments spawn half as many worker processes as reported CPU threads (`(processor-count) / 2`—which matches the physical core count on CPUs with 2 threads per core, or half the cores when SMT/hyperthreading is disabled). You can set the worker count explicitly with `--n-workers`:
```bash
racket -l- root-lts/xps/rubiks-cube-3k --n-workers 16
```
Run `racket -l- root-lts/xps/rubiks-cube-3k --help` to see all command-line options.

---

## Visualization & Analysis Tools

Exact copy-pastable commands (including the full path to the run's `.rktd` log file) are printed automatically in the terminal at the **beginning** and **end** of every training run:

1. **Log Analyzer** *(command printed at the start of a run)* — plot live or completed training and test curves (solve rate, expansions, solution length, timing):
   ```bash
   racket -l- root-lts/log-analysis "/path/to/xp_results/logs/<run>.rktd"
   ```
   *(Or run `racket -l- root-lts/log-analysis` with no arguments and click **Add logs…**.)*

2. **Replay GUI** *(command printed at the end of a run when a model is saved)* — interactively step through test solutions, inspect node expansions, and visualize policy and rerooting predictions at each state:
   ```bash
   racket -l- root-lts/replay-gui --log "/path/to/xp_results/logs/<run>.rktd"
   ```

---

## Citation

If you use this codebase or find Root-LTS useful in your research, please cite:

```bibtex
@misc{orseau2025exponentialspeedupsrerootinglevin,
      title={Exponential Speedups by Rerooting Levin Tree Search},
      author={Laurent Orseau and Marcus Hutter and Levi H. S. Lelis},
      year={2025},
      eprint={2412.05196},
      archivePrefix={arXiv},
      primaryClass={cs.AI},
      url={https://arxiv.org/abs/2412.05196},
}
```

---

## License and disclaimer

Copyright 2026 DeepMind Technologies Limited

All software is licensed under the Apache License, Version 2.0 (Apache 2.0);
you may not use this file except in compliance with the Apache 2.0 license.
You may obtain a copy of the Apache 2.0 license at:
https://www.apache.org/licenses/LICENSE-2.0

All other materials are licensed under the Creative Commons Attribution 4.0
International License (CC-BY). You may obtain a copy of the CC-BY license at:
https://creativecommons.org/licenses/by/4.0/legalcode

Unless required by applicable law or agreed to in writing, all software and
materials distributed here under the Apache 2.0 or CC-BY licenses are
distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,
either express or implied. See the licenses for the specific language governing
permissions and limitations under those licenses.

This is not an official Google product.
