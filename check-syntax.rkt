#lang racket/base

;; DrRacket's background check runs in another process, on the saved form of the
;; program, so it can't name the editors inside a score.  It gives a place in one
;; as a position in the program that is past any real one (source-map.rkt); take
;; those to the editors they stand for.

(require racket/class racket/gui/base framework
         drracket/private/syncheck/syncheck-local-member-names
         "source-map.rkt" (only-in "score-snip.rkt" score-snip%))
(provide score-check-mixin)

;; for a class that has Check Syntax's methods already
(define (score-check-mixin %)
  (class %
    (super-new)
    (inherit find-snip)

    ;; -> (values editor position), or (values #f #f) if it is gone
    (define (locate pos)
      (define-values (snip-pos n offset) (decode-position pos))
      (cond
        [(not snip-pos) (values this pos)]
        [else
         (define s (find-snip snip-pos 'after-or-none))
         (define t (and s (is-a? s score-snip%) (send s code-editor n)))
         (if (and t (<= offset (send t last-position))) (values t offset) (values #f #f))]))

    ;; wherever `args` has this editor and then one or two positions in it, put
    ;; the ones they stand for; #f if any is gone
    (define (relocate args)
      (let/ec return
        (let loop ([args args])
          (cond
            [(null? args) '()]
            [(and (eq? this (car args)) (pair? (cdr args)) (exact-integer? (cadr args)))
             (define-values (t pos) (locate (cadr args)))
             (unless t (return #f))
             (define more (cddr args))
             (if (and (pair? more) (exact-integer? (car more)))
                 (let-values ([(t2 pos2) (locate (car more))])
                   (unless (eq? t t2) (return #f))
                   (list* t pos pos2 (loop (cdr more))))
                 (list* t pos (loop more)))]
            [else (cons (car args) (loop (cdr args)))]))))

    (define-syntax-rule (relocating name ...)
      (begin
        (define/override (name . args)
          (define there (relocate args))
          (when there (super name . there)))
        ...))
    (relocating syncheck:add-arrow/name-dup/pxpy syncheck:add-tail-arrow
                syncheck:add-text-type syncheck:add-background-color
                syncheck:add-jump-to-definition/phase-level+space syncheck:add-require-open-menu
                syncheck:add-docs-menu syncheck:add-definition-target/phase-level+space
                syncheck:unused-binder syncheck:add-prefixed-require-reference syncheck:add-unused-require)
    ;; DrRacket 8.18 hangs placing a tooltip for an editor inside another one
    ;; (`tooltip-info->ltrb` steps from such an editor to itself, not outward),
    ;; so text in a score gets none
    (define/override (syncheck:add-mouse-over-status text start end str)
      (define there (relocate (list text start end str)))
      (when (and there (eq? (car there) this))
        (super syncheck:add-mouse-over-status . there)))
    (define/override (syncheck:add-id-set places name-dup?)
      (define there (map relocate places))
      (super syncheck:add-id-set (filter values there) name-dup?))

    ;; errors
    (define/override (highlight-range start end . args)
      (define-values (t from) (locate start))
      (define-values (t2 to) (locate end))
      (cond
        [(and (eq? t this) (eq? t2 this)) (super highlight-range start end . args)]
        [(and t (eq? t t2)) (send t highlight-range from to . args)]
        [else void]))))
