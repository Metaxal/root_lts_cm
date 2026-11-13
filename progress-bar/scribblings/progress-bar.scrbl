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

@(require (for-label racket/base
                     racket/contract
                     racket/math
                     "../main.rkt"))

@title{Progress Bar}
@author{Laurent Orseau}

@defmodule[progress-bar]

This module provides a simple, customizable text-based progress bar for console applications. It supports estimated time of arrival (ETA), distinct visual bars, and throttling to prevent console flooding.
The bar uses 8-step unicode blocks, so that even a bar of length 10 has 80 distinct visual states.

Example with both ratio and estimated times:
@verbatim{
 5359/10000 ( 53.6%)▕██████████▊         ▏2.7s / 5.1s (eta: 2.4s)
}

@section{Core Procedures}

@defproc[(make-progress-bar [#:total total real?]
                            [#:delay-ms delay-ms real? 10]
                            [#:bar-length bar-length integer? 20]
                            [#:ratio? ratio? boolean? #t]
                            [#:eta? eta? boolean? #t])
         progress-bar?]{

 Creates a new progress bar structure initialized at zero.

 @itemlist[
 @item{@racket[total]: The target value representing 100% completion.}
 @item{@racket[delay-ms]: The minimum time in milliseconds between visual updates to the console. This prevents slowing down the application with excessive I/O.}
 @item{@racket[bar-length]: The length of the visual bar in characters (excluding text statistics). If 0, the bar is not displayed.}
 @item{@racket[ratio?]: Whether to display the @tt{current/total} text ratio.}
 @item{@racket[eta?]: Whether to display the Elapsed Time, Estimated Time of Arrival (ETA), and Estimated Total Time (ETT).}
 ]
}

@defproc[(update-progress-bar! [pg progress-bar?]
                               [#:force? force? boolean? #f]
                               [#:pre pre string? ""]
                               [#:post post string? ""]
                               [#:increment increment real? 1]
                               [#:n new-n (or/c real? #f) #f])
         void?]{
 Updates the state of the progress bar and refreshes the display if enough time has passed (defined by @racket[delay-ms]) or if @racket[force?] is true.

 @itemlist[
 @item{@racket[pg]: The progress bar instance created by @racket[make-progress-bar].}
 @item{@racket[force?]: If @racket[#t], ignores @racket[delay-ms] and forces a redraw immediately.}
 @item{@racket[pre]: A string to display before the progress bar (e.g., a label).}
 @item{@racket[post]: A string to display after the progress bar.}
 @item{@racket[increment]: The amount to add to the current progress count. Defaults to 1.}
 @item{@racket[new-n]: If provided, sets the current progress to this absolute value, ignoring @racket[increment].}
 ]

 This function uses carriage returns (@racket["\r"]) to overwrite the current line.
}

@defproc[(clear-progress-bar [pg progress-bar?])
         void?]{
 Clears the current progress bar line from the console by overwriting it with spaces and returning the cursor to the beginning of the line.
}

@defstruct*[progress-bar ([total real?]
                          [delay-ms real?]
                          [bar-length integer?]
                          [ratio? boolean?]
                          [eta? boolean?]
                          [start-ms real?]
                          [n real?]
                          [last-update-ms real?]
                          [n-updates integer?]
                          [last-str-len integer?])]{
 The structure holding the state of the progress bar. Users generally do not need to access these fields directly.
}

@section{Utility Procedures}

@defproc[(make-bar-string [#:total total real?]
                          [#:n n real?]
                          [#:bar-length bar-length integer?])
         string?]{
 Generates just the visual bar portion as a string, without the ratio or ETA text.
}

@defproc[(ms->seconds-string [ms real?]) string?]{
 Converts a time in milliseconds to a string representation in seconds with one decimal place.
}

@section{Sequence Wrapper}

@defproc[(in-progress [seq sequence?]
                      [#:length len (or/c integer? #f) #f]
                      [#:delay-ms delay-ms real? 10]
                      [#:bar-length bar-length integer? 20]
                      [#:ratio? ratio? boolean? #t]
                      [#:eta? eta? boolean? #t]
                      [#:pre pre string? ""]
                      [#:post post string? ""]
                      [#:clear-after? clear-after? boolean? #t])
         sequence?]{

 A convenient wrapper for sequences to be used in @racket[for] loops. It automatically handles creating, updating, and clearing the progress bar.

 @itemlist[
 @item{@racket[seq]: The sequence to iterate over.}
 @item{@racket[len]: Explicit length of the sequence. If not provided, @racket[sequence-length] is used (which may force lazy sequences).}
 @item{@racket[pre]: A string to display before the progress bar.}
 @item{@racket[post]: A string to display after the progress bar.}
 @item{@racket[clear-after?]: If @racket[#t], the progress bar is cleared upon completion. If @racket[#f], a newline is printed instead.}
 ]
}

@section{Examples}

The easiest way to use the library is with the @racket[in-progress] sequence wrapper.

@codeblock{
 (require progress-bar)

 (for ([i (in-progress (in-range 10000))])
   (sleep 0.0005))

 (sleep 1)
}

For more complex scenarios where you need manual control over updates (e.g., updating based on bytes read or non-linear progress), use the core procedures.

@codeblock{
 (require progress-bar)

 (define total 10000)
 (define pg (make-progress-bar #:total total))

 (for ([i (in-range total)])
 ;; Update progress explicitly
 (update-progress-bar! pg #:n (+ i 1))
 (sleep 0.0007))

 ;; Force a final update to ensure 100% is shown
 (update-progress-bar! pg #:n total #:force? #t)

 (sleep 1)
 ;; Clean up the line
 (clear-progress-bar pg)
}
