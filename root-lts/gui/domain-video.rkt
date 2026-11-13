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

(require racket/class
         racket/file
         racket/system
         progress-bar
         "../domain.rkt"
         "../gui-domain.rkt"
         pict
         define2)

(provide ask/text
         ask/yes
         gui-domain-save-video)

(define (ask/text question)
  (displayln (string-append question " [y/n]"))
  (define answer (read-line))
  (cond [(string=? answer "y") #true]
        [(string=? answer "n") #false]
        [else (ask/text question)]))

(define (ask/yes _question)
  #true)

;; Requires `ffmpeg` in PATH.
(define (gui-domain-save-video gui-dom
                               #:! state
                               #:! actions
                               #:? [output-path (build-path (find-system-path 'temp-dir) "output.mp4")]
                               #:? [ask ask/text])
  (define state->pict (gui-domain-state->pict gui-dom))
  (define transition (domain-transition gui-dom))

  (define ffmpeg-path (find-executable-path "ffmpeg"))
  (cond
    [(not ffmpeg-path)
     (eprintf "Cannot find ffmpeg. Aborting.\n")
     #f]
    [else
     (define abs-output-path (path->complete-path output-path))
     (define dir (make-temporary-directory))

     (with-handlers ([(λ (_) #t)
                      (λ (e)
                        (when (directory-exists? dir)
                          (delete-directory/files dir))
                        (raise e))])
       (displayln "Generating images")
       (define total-frames (+ 1 (vector-length actions)))
       (define pg (make-progress-bar #:bar-length 40 #:total total-frames))
       (for/fold ([state state])
                 ([act (in-sequences actions '(#f))] ; #f to get the last state too
                  [i (in-naturals 1)])
         (update-progress-bar! pg #:n i #:force? (= i total-frames))
         (define p (state->pict state))
         (send (pict->bitmap p)
               save-file
               (build-path dir (format "img-~a.png" i))
               'png)
         (if act (transition state act) state))
       (clear-progress-bar pg)

       (parameterize ([current-directory dir])
         ;; Create a palette for best colors and compression
         (unless (system* ffmpeg-path
                          "-y" "-i" "img-%d.png" "-vf" "scale=-2:-2,palettegen" "palette.png")
           (error 'gui-domain-save-video "ffmpeg palette generation failed"))
         (unless (system*
                  ffmpeg-path
                  "-y"
                  "-framerate" "10"
                  "-i" "img-%d.png"
                  "-i" "palette.png"
                  ;; Pad odd dimensions if necessary, apply palette, hold last frame for 2s
                  "-lavfi" "scale=-2:-2, tpad=stop_mode=clone:stop_duration=2 [x]; [x][1:v] paletteuse"
                  "-c:v" "libx264"
                  "-preset" "veryslow"
                  abs-output-path)
           (error 'gui-domain-save-video "ffmpeg video encoding failed"))))

     (when (ask "Do you want to remove intermediate files?")
       (displayln "Deleting images")
       (delete-directory/files dir))

     abs-output-path]))

(module+ test
  (require rackunit
           racket/port)
  (when (find-executable-path "ffmpeg")
    (define dom
      (domain/kw #:state? integer?
                 #:n-actions 2
                 #:solved? (λ (s) (= s 2))
                 #:transition (λ (s a) (+ s a 1))))
    (define gdom
      (gui-domain/kw dom
                     #:label "tiny"
                     #:state->pict (λ (_s) (filled-rectangle 16 16 #:color "blue"))))
    (define out-mp4 (make-temporary-file "domain-video-test-~a.mp4"))
    (dynamic-wind
     void
     (λ ()
       (define saved
         (parameterize ([current-output-port (open-output-nowhere)]
                        [current-error-port (open-output-nowhere)])
           (gui-domain-save-video gdom
                                  #:state 0
                                  #:actions #(0 0)
                                  #:output-path out-mp4
                                  #:ask ask/yes)))
       (check-equal? saved (path->complete-path out-mp4))
       (check-true (> (file-size out-mp4) 0)))
     (λ ()
       (when (file-exists? out-mp4)
         (delete-file out-mp4))))))
