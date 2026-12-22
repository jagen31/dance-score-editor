#lang racket/base

;; The score's colours follow DrRacket's colour scheme

(require rackunit racket/class racket/gui/base framework
         (only-in "../text-files.rkt" score-text-mixin)
         (only-in "../score-snip.rkt" score-snip%)
         "../theme.rkt")

(preferences:low-level-put-preferences (lambda (names vals) (void)))

;; the colour at the panel's background, between the Reflected box and the R button
(define (background-of s)
  (define dc (new bitmap-dc% [bitmap (make-bitmap 400 200)]))
  (send s draw dc 0 0 0 0 400 200 0 0 'no-caret)
  (define c (make-object color%))
  (send dc get-pixel 160 10 c)
  (list (send c red) (send c green) (send c blue)))

(test-case "the score draws in the colour scheme, and follows a change to it"
  (define frame (new frame% [label "score"] [width 900] [height 700]))
  (define canvas (new editor-canvas% [parent frame]))
  (define p (new (score-text-mixin (text:clever-file-format-mixin text:basic%))))
  (send canvas set-editor p)
  (define s (new score-snip%))
  (send p insert s)
  (define (scheme-background)
    (define c (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))
    (list (send c red) (send c green) (send c blue)))
  (color-prefs:set-current-color-scheme 'classic)
  (check-equal? (background-of s) (scheme-background))
  (color-prefs:set-current-color-scheme 'white-on-black)
  (check-equal? (background-of s) (scheme-background))
  (check-not-equal? (background-of s) '(255 255 255)))

(test-case "a score drawn on its own, for a document, is light"
  (color-prefs:set-current-color-scheme 'white-on-black)
  (check-equal? (background-of (new score-snip%)) '(255 255 255)))

(test-case "text takes the colour the same kind of thing has in code"
  (define (rgb c) (list (send c red) (send c green) (send c blue)))
  (color-prefs:set-current-color-scheme 'white-on-black)
  (check-equal? (rgb (hash-ref (scheme-theme) 'keyword)) '(157 157 250))
  (check-equal? (rgb (hash-ref (scheme-theme) 'comment)) '(249 148 40))
  (color-prefs:set-current-color-scheme 'classic)
  (check-equal? (rgb (hash-ref (scheme-theme) 'constant)) '(41 128 38)))
