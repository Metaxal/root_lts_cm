# root-lts

Implementation of **Root-LTS (√LTS)**: an efficient search-and-learning algorithm for deterministic combinatorial environments based on Levin Tree Search with Context Models (LTS+CM).

For theoretical background and empirical results, see:
> **Exponential Speedups by Rerooting Levin Tree Search**\
> Laurent Orseau, Marcus Hutter, and Levi H. S. Lelis\
> [arXiv:2412.05196](https://arxiv.org/abs/2412.05196)

## Installation

See the repository root [README.md](../README.md) for full installation instructions (requires **Racket ≥ 8.16**, a C compiler, `make`, and Linux or macOS):

<!-- Uncomment once registered on pkgs.racket-lang.org:
```bash
raco pkg install --auto --update-deps root-lts
```
-->

```bash
git clone https://github.com/google-deepmind/root_lts_cm.git
cd root_lts_cm
make install
```

## Quick Start

```bash
racket -l- root-lts/xps/rubiks-cube-3k
racket -l- root-lts/xps/boxoban-3k
racket -l- root-lts/xps/stp5x5-3k
```

## Graphical Analysis

Exact commands with the full log path are printed at the start and end of each run:

- **Log Analyzer**: `racket -l- root-lts/log-analysis "/path/to/log.rktd"`
- **Replay GUI**: `racket -l- root-lts/replay-gui --log "/path/to/log.rktd"`

## License

Apache-2.0
