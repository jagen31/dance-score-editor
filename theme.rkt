#lang racket/base

;; The score's colours, by role, from DrRacket's colour scheme:
;;
;;   background  behind everything      text     notes, labels, staff lines
;;   muted       secondary text         faint    hints
;;   line        borders                grid     the beat lines
;;   panel       buttons, headers       accent   the selection, cursors
;;   accent-mid / accent-soft  the accent, fainter
;;   error       recording, errors      on-error text on `error`
;;   realized    a viewer's notes; realized-soft, fainter
;;
;; The scheme gives the background, the text and the accents; the greys are
;; mixed from the background and the text.

(require racket/class racket/draw racket/snip framework)
(provide light-theme scheme-theme)

(define (mix a b t)
  (define (ch f) (inexact->exact (round (+ (* t (f a)) (* (- 1 t) (f b))))))
  (make-color (ch (λ (c) (send c red))) (ch (λ (c) (send c green))) (ch (λ (c) (send c blue)))))
(define (luminance c) (/ (+ (* 0.3 (send c red)) (* 0.59 (send c green)) (* 0.11 (send c blue))) 255))

(define (make-theme bg fg accent error realized)
  (hasheq 'background bg 'text fg
          'muted (mix fg bg 0.55) 'faint (mix fg bg 0.38) 'line (mix fg bg 0.25)
          'grid (mix fg bg 0.12) 'panel (mix fg bg 0.06)
          'accent accent 'accent-mid (mix accent bg 0.5) 'accent-soft (mix accent bg 0.2)
          'error error 'on-error (if (> (luminance error) 0.55) (make-color 0 0 0) (make-color 255 255 255))
          'realized realized 'realized-soft (mix realized bg 0.6)))

;; for a score drawn on its own, as a picture in a document
(define light-theme
  (make-theme (make-color 255 255 255) (make-color 0 0 0)
              (make-color 30 110 230) (make-color 220 40 40) (make-color 60 80 140)))

;; a colour of the scheme, or `default` where the scheme has none (outside
;; DrRacket, only the framework's own entries exist)
(define (scheme-color name default)
  (with-handlers ([exn:fail? (λ (e) default)])
    (define v (color-prefs:lookup-in-color-scheme name))
    (cond
      [(is-a? v color%) v]
      [(and (is-a? v style-delta%)
            (let-values ([(r g b) (send (send v get-foreground-mult) get)]) (= 0 r g b)))
       (define-values (r g b) (send (send v get-foreground-add) get))
       (make-color r g b)]
      [else default])))

(define (scheme-theme)
  (define (from name role) (scheme-color name (hash-ref light-theme role)))
  (make-theme (from 'framework:basic-canvas-background 'background)
              (from 'framework:default-text-color 'text)
              (from 'drracket:syncheck:var-arrow 'accent)              ; Check Syntax's arrows
              (from 'framework:syntax-color:scheme:error 'error)
              (from 'framework:syntax-color:scheme:constant 'realized)))
