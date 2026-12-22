#lang racket/base

;; A juggler's figure on each beat: where the arms are, and the throw

(require racket/match racket/class racket/draw "../kind.rkt"
         (only-in jongle/private/jongle-draw draw-juggler/scaled))
(provide juggle)

;; a figure: (vector arms hand kind), kind 'hold for no throw
(define ARMS '(sides left_over_right right_over_left))
(define THROWS '((right cross) (right up) (right shuttle) (left cross) (left up) (left shuttle) (right hold)))
(define W 44)
(define FIGURE-H 56)
(define LABEL-H 14)
(define LABEL-FONT (make-object font% 9 'default 'normal 'normal))

(define (figure-art f)
  (string-append (format "arms ~a" (vector-ref f 0))
                 (if (eq? (vector-ref f 2) 'hold) "" (format "\nthrow ~a ~a" (vector-ref f 1) (vector-ref f 2)))))
(define (read-figure ds)
  (match ds
    [(list (list 'group 'arms a)) (vector a 'right 'hold)]
    [(list (list 'group 'arms a) (list 'group 'throw h k)) (vector a h k)]
    [_ #f]))

(define (throw-label f)
  (if (eq? (vector-ref f 2) 'hold) "hold" (format "~a ~a" (if (eq? (vector-ref f 1) 'left) "L" "R") (vector-ref f 2))))
;; the figure, with an arrow for the throw, and the throw under it
(define (figure-pict f)
  (drawn-pict W (+ FIGURE-H LABEL-H)
   (lambda (dc dx dy)
     (draw-juggler/scaled dc dx dy W FIGURE-H (symbol->string (vector-ref f 0))
                          (if (eq? (vector-ref f 2) 'hold) '()
                              (list (list (symbol->string (vector-ref f 1)) (symbol->string (vector-ref f 2)))))
                          #:line-boost 2.2)
     (send dc set-font LABEL-FONT)
     (send dc set-text-foreground (make-object color% 120 120 120))
     (send dc draw-text (throw-label f) (+ dx 4) (+ dy FIGURE-H)))))

(define (next x xs) (cadr (append (or (member x xs) xs) xs)))
;; the throw under the figure goes to the next; the figure, to the next arms
(define (click f x y)
  (values (if (>= y FIGURE-H)
              (let ([th (next (list (vector-ref f 1) (vector-ref f 2)) THROWS)])
                (vector (vector-ref f 0) (car th) (cadr th)))
              (vector (next (vector-ref f 0) ARMS) (vector-ref f 1) (vector-ref f 2)))
          #f))

(define juggle
  (column-kind #:name 'juggle #:new-item (lambda () (vector 'sides 'right 'cross))
               #:item->art figure-art #:art->item read-figure
               #:size (list W (+ FIGURE-H LABEL-H)) #:item->pict figure-pict #:click click
               #:empty-hint "click to add a juggler"))
