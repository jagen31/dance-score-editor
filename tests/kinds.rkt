#lang racket/base

;; Kinds of track, as the score finds them

(require rackunit racket/class racket/gui/base framework "../kind.rkt" "../emit.rkt"
         (only-in "../score-snip.rkt" score-snip%))

(preferences:low-level-put-preferences (lambda (names vals) (void)))

(check-equal? (kind-names) '(code notes viewer dance juggle))

(define dance (kind-ref 'dance))
(define (dance-proc name) (kind-proc dance name))

(test-case "a pose: the facing under the figure turns it; an arm follows the mouse"
  (define-values (turned grip) ((dance-proc 'click) (vector 6 6 'towards) 10 90))
  (check-equal? turned (vector 6 6 'right))
  (check-false grip)
  (define-values (moved arm) ((dance-proc 'click) (vector 6 6 'towards) 40 10))
  (check-not-false arm)
  (define dragged ((dance-proc 'drag) moved arm 22 0))   ; straight up
  (check-equal? (vector-ref dragged (if (eq? arm 'l) 0 1)) 12))

(test-case "typing poses"
  (define typed (dance-proc 'typed))
  (check-equal? (typed '(#\h)) 'more)
  (check-equal? (typed '(#\h #\u)) 'more)
  (check-equal? (typed '(#\h #\u #\g)) (vector 9 1 'left))
  (check-false (typed '(#\x)))
  (check-false (typed '(#\h #\p))))

(test-case "a juggler: the throw under the figure, and the arms"
  (define click (kind-proc (kind-ref 'juggle) 'click))
  (define-values (thrown _1) (click (vector 'sides 'right 'cross) 10 60))
  (check-equal? thrown (vector 'sides 'right 'up))
  (define-values (crossed _2) (click (vector 'sides 'right 'cross) 10 10))
  (check-equal? crossed (vector 'left_over_right 'right 'cross)))

(test-case "a score with every kind of track draws, one that isn't installed too"
  (define-values (tracks cols pre post reflected)
    (score-text->state
     (string-append "score:\n  notes:\n    at [interval 0 1]: note c 0 4\n"
                    "  dance:\n    at [interval 0 0.25]: at [facing left]: arm_diagram 12 3\n"
                    "  juggle:\n    at [interval 0 0.25]: arms sides\n"
                    "  code:\n    at [interval 0 1]: motif\n"
                    "  viewer:\n    motif\n"
                    "  drums:\n    at [interval 0 1]: hit snare\n    at [interval 1 2]: hit kick\n")))
  (define s (new score-snip% [tracks tracks] [cols cols]))
  (define bm (make-bitmap 1200 1200))
  (define dc (new bitmap-dc% [bitmap bm]))
  (define w (box 0)) (define h (box 0))
  (send s get-extent dc 0 0 w h)
  (check-true (> (unbox h) 300))
  (send s draw dc 0 0 0 0 1200 1200 0 0 'no-caret))

;; --- clicking, dragging and typing, as DrRacket sends them --------------

(require (only-in "../text-files.rkt" score-text-mixin) racket/runtime-path)
(define-runtime-path score-snip.rkt "../score-snip.rkt")
(define-values (CELL-W MARGIN STACK-TOP TRACK-HDR-H)
  (parameterize ([current-namespace (module->namespace score-snip.rkt)])
    (apply values (map eval '(CELL-W MARGIN STACK-TOP TRACK-HDR-H)))))

(test-case "a dance track: add, turn, drag an arm, type a pose, delete"
  (define frame (new frame% [label "score"] [width 900] [height 700]))
  (define canvas (new editor-canvas% [parent frame]))
  (define (settle) (for ([_ (in-range 6)]) (yield) (sleep/yield 0.01)))
  (define p (new (score-text-mixin (text:clever-file-format-mixin text:basic%))))
  (send canvas set-editor p)
  (define s (new score-snip% [tracks (list (track 'dance "" (make-hash) 0 17))]))
  (send p insert s) (settle)
  (define-values (sx sy)
    (let ([x (box 0.0)] [y (box 0.0)])
      (send p get-snip-location s x y)
      (send p editor-location-to-dc-location (unbox x) (unbox y))))
  (define (ev type x y)
    (new mouse-event% [event-type type] [x (inexact->exact (round x))] [y (inexact->exact (round y))]
         [left-down (and (memq type '(left-down motion)) #t)] [right-down (eq? type 'right-down)]))
  (define (at col dy) (values (+ sx MARGIN (* col CELL-W) (/ CELL-W 2)) (+ sy STACK-TOP TRACK-HDR-H dy)))
  (define (send-ev type x y) (send s on-event (send canvas get-dc) sx sy 0 0 (ev type x y)))
  (define (click col dy [down 'left-down] [up 'left-up])
    (define-values (x y) (at col dy))
    (send-ev down x y) (send-ev up x y) (settle))
  (define (key c) (send s on-char (send canvas get-dc) sx sy 0 0 (new key-event% [key-code c])))
  ;; a double click restores the tracks from before its first click: read them anew
  (define (poses) (for/hash ([(k v) (in-hash (track-data (car (get-field tracks s))))]) (values k v)))

  (click 2 40)
  (check-equal? (poses) (hash 2 (vector 6 6 'towards)))
  (click 2 90)
  (check-equal? (poses) (hash 2 (vector 6 6 'right)))
  (define-values (x y) (at 2 30))
  (send-ev 'left-down (+ x 10) y) (send-ev 'motion x (- y 28)) (send-ev 'left-up x (- y 28)) (settle)
  (check-equal? (poses) (hash 2 (vector 12 6 'right)))
  (click 6 40) (click 6 40)
  (for ([c (in-string "hug")]) (key c)) (settle)
  (check-equal? (poses) (hash 2 (vector 12 6 'right) 6 (vector 9 1 'left)))
  (key 'escape) (key 'escape)
  (click 2 40 'right-down 'right-up)
  (check-equal? (poses) (hash 6 (vector 9 1 'left))))

(test-case "the score draws in the colour scheme, and follows a change to it"
  (define frame (new frame% [label "score"] [width 900] [height 700]))
  (define canvas (new editor-canvas% [parent frame]))
  (define p (new (score-text-mixin (text:clever-file-format-mixin text:basic%))))
  (send canvas set-editor p)
  (define s (new score-snip%))
  (send p insert s)
  (define bm (make-bitmap 400 200))
  (define dc (new bitmap-dc% [bitmap bm]))
  ;; the panel's background, between the Reflected box and the R button
  (define (background)
    (send s draw dc 0 0 0 0 400 200 0 0 'no-caret)
    (define c (make-object color%))
    (send dc get-pixel 160 10 c)
    (list (send c red) (send c green) (send c blue)))
  (define (scheme-background)
    (define c (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))
    (list (send c red) (send c green) (send c blue)))
  (color-prefs:set-current-color-scheme 'classic)
  (check-equal? (background) (scheme-background))
  (color-prefs:set-current-color-scheme 'white-on-black)
  (check-equal? (background) (scheme-background))
  (check-not-equal? (background) '(255 255 255)))

(test-case "a score drawn on its own, for a document, is in the light default"
  (color-prefs:set-current-color-scheme 'white-on-black)
  (define bm (make-bitmap 400 200))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send (new score-snip%) draw dc 0 0 0 0 400 200 0 0 'no-caret)
  (define c (make-object color%))
  (send dc get-pixel 160 10 c)
  (check-equal? (list (send c red) (send c green) (send c blue)) '(255 255 255)))
