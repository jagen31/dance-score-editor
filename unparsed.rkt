#lang racket/base

;; Parse art code kept as a string into a list of groups, with the bindings of
;; `ctx`, as if it were written there.

(require shrubbery/parse)
(provide string->groups)

(define (string->groups str ctx)
  (define top (syntax->list (parse-all (open-input-string str) #:source (syntax-source ctx))))
  (for/list ([g (in-list (cdr top))])
    (let rescope ([s g])
      (define d (syntax-e s))
      (datum->syntax ctx
                     (let loop ([d d])
                       (cond [(pair? d) (cons (loop (car d)) (loop (cdr d)))]
                             [(syntax? d) (rescope d)]
                             [else d]))
                     s s))))
