#lang racket/base

;; Notes on a staff, and a viewer: a staff filled by realizing tonart code

(require racket/match racket/runtime-path "../kind.rkt" (only-in "../emit.rkt" row->pitch pitch->row))
(provide notes viewer)

(define (note-art row acc shift)
  (define-values (letter oct) (row->pitch row shift))
  (format "note ~a ~a ~a" letter acc oct))
(define (read-note ds shift)
  (match ds
    [(list (list 'group 'note (? letter? letter) acc ... (? exact-integer? oct)))
     (define a (match acc [(list (? exact-integer? a)) a] [(list '(op -) (? exact-integer? a)) (- a)] [_ #f]))
     (and a (cons (pitch->row letter (- oct shift)) a))]
    [_ #f]))
(define (letter? x) (memq x '(a b c d e f g)))
(define (accidental-label a) (case a [(1) "#"] [(2) "x"] [(-1) "b"] [(-2) "bb"] [else ""]))

(define notes
  (grid-kind #:name 'notes #:new-item (lambda () 0)
             #:item->art note-art #:art->item read-note #:rest "music_rest"
             #:item-label accidental-label
             #:click (lambda (acc down?) (max -2 (min 2 (+ acc (if down? -1 1)))))
             #:shift "oct"))

(define-runtime-path chuck-audio "../chuck-audio.rkt")
;; the realizer's notes, (vector start end letter acc oct) in beats, laid
;; out in 16th columns
(define (realize-notes code module)
  (define-values (ns err) ((dynamic-require chuck-audio 'realize-art->notes) code module))
  (values (and ns
               (for/list ([n (in-list ns)])
                 (match-define (vector start end letter acc oct) n)
                 (vector (max 0 (inexact->exact (round (* start 4))))
                         (pitch->row letter oct)
                         (max 1 (inexact->exact (round (* (- end start) 4))))
                         acc)))
          err))

(define viewer
  (grid-kind #:name 'viewer #:new-item (lambda () 0)
             #:item->art note-art #:art->item read-note #:rest "music_rest"
             #:item-label accidental-label
             #:realize realize-notes))
