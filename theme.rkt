#lang racket/base

;; The score's colours, from DrRacket's colour scheme (see `make-theme` in
;; kind.rkt for the roles).

(require racket/class racket/draw racket/snip framework "kind.rkt")
(provide scheme-theme)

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
  (define light (current-theme))
  (make-theme #:background (scheme-color 'framework:basic-canvas-background (hash-ref light 'background))
              #:text (scheme-color 'framework:default-text-color (hash-ref light 'text))
              #:accent (scheme-color 'drracket:syncheck:var-arrow (hash-ref light 'accent))
              #:error (scheme-color 'framework:syntax-color:scheme:error (hash-ref light 'error))
              #:realized (scheme-color 'framework:syntax-color:scheme:constant (hash-ref light 'realized))))
