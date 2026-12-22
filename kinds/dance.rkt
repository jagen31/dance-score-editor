#lang racket/base

;; A dancer's arms, a pose on each beat

(require racket/match racket/class racket/draw "../kind.rkt"
         (only-in "../dancer-draw.rkt" draw-dancer dancer-arm-target dancer-arm-hour))
(provide dance)

;; a pose: (vector left-hour right-hour facing)
(define FACINGS '(towards right away left))
(define W 44)
(define FIGURE-H 84)
(define LABEL-H 14)
(define LABEL-FONT (make-object font% 9 'default 'normal 'normal))

(define (pose-art p)
  (format "at [facing ~a]: arm_diagram ~a ~a" (vector-ref p 2) (vector-ref p 0) (vector-ref p 1)))
(define (read-pose ds)
  (match ds
    [(list (list 'group 'at (list 'brackets (list 'group 'facing (? facing? f)))
                 (list 'block (list 'group 'arm_diagram (? real? l) (? real? r)))))
     (vector l r f)]
    [_ #f]))
(define (facing? f) (memq f FACINGS))

;; the facing used to go outside the interval
(define (old-form d)
  (match d
    [(list 'group 'at (list 'brackets (list 'group 'facing f))
           (list 'block (list 'group 'at (list 'brackets (list 'group 'interval s e)) body)))
     (list s e (list (list 'group 'at (list 'brackets (list 'group 'facing f)) body)))]
    [_ #f]))

;; the figure, and its facing under it
(define (pose-pict p)
  (drawn-pict W (+ FIGURE-H LABEL-H)
   (lambda (dc dx dy)
     (draw-dancer dc dx dy W FIGURE-H (vector-ref p 0) (vector-ref p 1) (vector-ref p 2))
     (send dc set-font LABEL-FONT)
     (send dc set-text-foreground (make-object color% 120 120 120))
     (send dc draw-text (symbol->string (vector-ref p 2)) (+ dx 2) (+ dy FIGURE-H)))))

(define (set-arm p which hour)
  (if (eq? which 'l) (vector hour (vector-ref p 1) (vector-ref p 2)) (vector (vector-ref p 0) hour (vector-ref p 2))))
;; the facing under the figure turns it; an arm follows the mouse
(define (click p x y)
  (cond
    [(>= y FIGURE-H)
     (define next (cadr (append (member (vector-ref p 2) FACINGS) FACINGS)))
     (values (vector (vector-ref p 0) (vector-ref p 1) next) #f)]
    [else
     (define-values (which hour)
       (dancer-arm-target 0 0 W FIGURE-H (vector-ref p 2) (vector-ref p 0) (vector-ref p 1) x y))
     (values (set-arm p which hour) which)]))
(define (drag p which x y)
  (set-arm p which (dancer-arm-hour 0 0 W FIGURE-H (vector-ref p 2) which x y)))

;; typing poses: a facing on the home row (h j k l), then the right arm and
;; the left as keys on the hexagon around it, each key's clock hour
(define TYPED-FACINGS (hash #\h 'left #\j 'towards #\k 'away #\l 'right))
(define KB-ROWS (vector "qwertyuiop" "asdfghjkl;" "zxcvbnm,./"))
(define (hex-hour center ch)
  (define (at r i) (and (>= i 0) (< i (string-length (vector-ref KB-ROWS r)))
                        (string-ref (vector-ref KB-ROWS r) i)))
  (define i (for/first ([c (in-string (vector-ref KB-ROWS 1))] [k (in-naturals)]
                        #:when (char=? c center)) k))
  (and i
       (for/first ([pr (in-list (list (cons (at 1 (- i 1)) 9) (cons (at 0 i) 11)
                                      (cons (at 0 (+ i 1)) 1) (cons (at 1 (+ i 1)) 3)
                                      (cons (at 2 i) 5) (cons (at 2 (- i 1)) 7)))]
                   #:when (and (car pr) (char=? (car pr) ch)))
         (cdr pr))))
(define (typed keys)
  (match keys
    [(list f) (and (hash-ref TYPED-FACINGS f #f) 'more)]
    [(list f r) (and (hex-hour f r) 'more)]
    [(list f r l)
     (define left (hex-hour f l))
     (and left (vector left (hex-hour f r) (hash-ref TYPED-FACINGS f)))]
    [_ #f]))
(define (typed-status keys)
  (match keys
    ['() "facing?"]
    [(list f) (format "~a · R?" (hash-ref TYPED-FACINGS f))]
    [(list f r) (format "~a · R~a · L?" (hash-ref TYPED-FACINGS f) (hex-hour f r))]
    [_ ""]))

(define dance
  (column-kind #:name 'dance #:new-item (lambda () (vector 6 6 'towards))
               #:item->art pose-art #:art->item read-pose #:old-form old-form
               #:size (list W (+ FIGURE-H LABEL-H)) #:item->pict pose-pict
               #:click click #:drag drag
               #:typed typed #:typed-status typed-status
               #:typed-hint "hjkl facing, then R arm, L arm"))
