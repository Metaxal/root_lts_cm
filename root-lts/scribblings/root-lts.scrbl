#lang scribble/manual
@;{ Copyright 2026 DeepMind Technologies Limited.

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

https://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License. }

@require[@for-label[root-lts
                    racket/base]]

@title{Root-LTS (√LTS)}
@author{Laurent Orseau}

@defmodule[root-lts]

Root-LTS (√LTS) is an efficient search-and-learning algorithm for deterministic environments
based on Levin Tree Search with Context Models (LTS+CM). By rerooting the search at promising
intermediate nodes and performing online policy updates with cost-function filtration, √LTS
achieves rapid policy bootstrapping and significant reductions in search effort across complex
combinatorial domains.

@table-of-contents[]

@section{Overview}

The algorithm alternates between two phases:
@itemlist[
  @item{@bold{Search & Data Collection:} Workers perform √LTS tree search on problem instances using
        a Contextual Database (CDB) policy predictor with rerooting weights.}
  @item{@bold{Optimization:} The server aggregates worker gradients and performs batched Adam updates
        with cost-function filtration.}
]

@section{Key Modules}

@itemlist[
  @item{@filepath{root-lts/root-lts.rkt}: Core √LTS search algorithm and tree expansion routines.}
  @item{@filepath{root-lts/cdb.rkt}: Contextual Database for fast policy and rerooting weight prediction.}
  @item{@filepath{root-lts/domain.rkt}: Standard domain abstraction interface for states, actions, and transitions.}
  @item{@filepath{root-lts/search-and-learn-server.rkt}: Orchestration server for distributed search and learning.}
  @item{@filepath{root-lts/search-and-learn-worker.rkt}: Worker process for search execution and gradient computation.}
  @item{@filepath{root-lts/root-lts-cost-function.rkt}: Cost-function filtration and √LTS cost updates.}
  @item{@filepath{root-lts/log-analysis.rkt}: GUI tool for visualizing learning curves, expansions, and solution lengths.}
]

@section{Supported Domains}

The package includes benchmark implementations for:
@itemlist[
  @item{@bold{Sokoban / Boxoban}: Standard (50k) and Hard (450k) benchmarks.}
  @item{@bold{Sliding-Tile Puzzle (STP)}: 5×5, 6×6, and 7×7 puzzles.}
  @item{@bold{Rubik's Cube}: 3×3×3 and Rubik's Revenge (4×4×4).}
  @item{@bold{The Witness}: Procedurally generated maze/path puzzles.}
  @item{@bold{Lights Out}: 7×7 (fully observable) and POLO-19 (19×19 partially observable with 5×5 local window).}
  @item{@bold{Grid TSP}: 12-city traveling salesperson problem instances.}
]

