#lang racket/base

;; The kinds of track a score can hold.  The score provides three shapes of
;; track, and a kind fills one in with what its items are:
;;
;;   column  one item per beat (a dancer's pose, a juggler's figure)
;;   grid    items on rows, each spanning beats (notes on pitches)
;;   span    text spanning beats (code; the score's own)
;;
;; A kind writes its items as art and reads them back; the score does the
;; rest, the `at [interval a b]` around each item included.  A package adds
;; kinds by naming them in its info.rkt:
;;
;;   (define score-kinds '(("my-kinds.rkt" dance)))

(require racket/list racket/promise racket/class racket/draw setup/getinfo (only-in pict dc))
(provide (struct-out kind) column-kind grid-kind code-kind kind-proc kind-ref kind-names drawn-pict
         theme-color current-theme make-theme)

;; shape: 'column, 'grid or 'span.  label: the coordinate a track's label
;; names, so `notes melody:` is `at [voice melody]: ...`.  sounds?: whether
;; playing a score keeps the track.  procs: the shape's procedures, by name.
(struct kind (name shape label sounds? procs))
(define (kind-proc k name) (hash-ref (kind-procs k) name #f))

;; new-item : -> item
;; item->art : item -> string, the art at its beat, inside the interval
;; art->item : (listof group-datum) -> item or #f if it can't hold them
;; old-form : group-datum -> (list start end (listof group-datum)) or #f, for
;;   art the kind used to write some other way
;; size : (list width height) of an item's picture
;; item->pict : item -> pict
;; click : item x y -> (values item grip), x and y within the picture; a grip
;;   other than #f means dragging goes on to `drag`
;; drag : item grip x y -> item
;; typed : (listof char) -> item, 'more, or #f if the last key means nothing,
;;   for typing items in one after another (a double click starts it)
;; typed-status : (listof char) -> string, what is typed so far
;; typed-hint : string, the keys, shown while typing
;; empty-hint : string, shown on a track with no items
(define (column-kind #:name name #:label [label 'voice] #:sounds? [sounds? #f]
                     #:new-item new-item #:item->art item->art #:art->item art->item
                     #:old-form [old-form #f]
                     #:size [size '(44 44)] #:item->pict [item->pict #f]
                     #:click [click (lambda (item x y) (values item #f))] #:drag [drag #f]
                     #:typed [typed #f] #:typed-status [typed-status (lambda (keys) "")]
                     #:typed-hint [typed-hint ""] #:empty-hint [empty-hint #f])
  (kind name 'column label sounds?
        (hasheq 'new-item new-item 'item->art item->art 'art->item art->item 'old-form old-form
                'size size 'item->pict item->pict 'click click 'drag drag
                'typed typed 'typed-status typed-status 'typed-hint typed-hint 'empty-hint empty-hint)))

;; item->art : row item shift -> string
;; art->item : (listof group-datum) shift -> (cons row item) or #f
;; rest : string or #f, the art written where nothing is, and skipped reading
;; item-label : item -> string, drawn on the item
;; click : item shift-down? -> item
;; shift : string or #f, the label of −/+ buttons that change the shift
;;   given to item->art and art->item (an octave, for notes)
;; realize : #f, or code module-path -> (values (listof (vector col row span item)) error)
;;   for a grid filled by realizing code rather than by clicking
(define (grid-kind #:name name #:label [label 'voice] #:sounds? [sounds? #t]
                   #:new-item new-item #:item->art item->art #:art->item art->item
                   #:rest [rest #f] #:item-label [item-label #f] #:click [click #f]
                   #:shift [shift #f] #:realize [realize #f])
  (kind name 'grid label sounds?
        (hasheq 'new-item new-item 'item->art item->art 'art->item art->item 'rest rest
                'item-label item-label 'click click 'shift shift 'realize realize)))

;; The colours a score draws with, by role.  While it draws, the score sets
;; `current-theme` from the user's colour scheme, so a kind's picture can use
;; (theme-color 'muted) and follow it:
;;
;;   background  behind everything      text     notes, labels, staff lines
;;   muted       secondary text         faint    hints
;;   line        borders                grid     the beat lines
;;   panel       buttons, headers       accent   the selection, cursors
;;   accent-mid / accent-soft  the accent, fainter
;;   error       recording, errors      on-error text on `error`
;;   realized    what realizing code drew; realized-soft, fainter
(define (mix a b t)
  (define (ch f) (inexact->exact (round (+ (* t (f a)) (* (- 1 t) (f b))))))
  (make-color (ch (λ (c) (send c red))) (ch (λ (c) (send c green))) (ch (λ (c) (send c blue)))))
(define (luminance c) (/ (+ (* 0.3 (send c red)) (* 0.59 (send c green)) (* 0.11 (send c blue))) 255))
;; a theme from the scheme's own colours; the rest are mixed from them
(define (make-theme #:background bg #:text fg #:accent accent #:error error #:realized realized)
  (hasheq 'background bg 'text fg
          'muted (mix fg bg 0.55) 'faint (mix fg bg 0.38) 'line (mix fg bg 0.25)
          'grid (mix fg bg 0.12) 'panel (mix fg bg 0.06)
          'accent accent 'accent-mid (mix accent bg 0.5) 'accent-soft (mix accent bg 0.2)
          'error error 'on-error (if (> (luminance error) 0.55) (make-color 0 0 0) (make-color 255 255 255))
          'realized realized 'realized-soft (mix realized bg 0.6)))
(define current-theme
  (make-parameter (make-theme #:background (make-color 255 255 255) #:text (make-color 0 0 0)
                              #:accent (make-color 30 110 230) #:error (make-color 220 40 40)
                              #:realized (make-color 60 80 140))))
(define (theme-color role) (hash-ref (current-theme) role))

;; a pict drawn by `draw` : dc x y -> any, which may leave the dc changed
(define (drawn-pict w h draw)
  (dc (lambda (d x y)
        (define saved
          (for/list ([get (in-list (list (lambda () (send d get-pen)) (lambda () (send d get-brush))
                                         (lambda () (send d get-font)) (lambda () (send d get-text-foreground))
                                         (lambda () (send d get-text-background)) (lambda () (send d get-text-mode))
                                         (lambda () (send d get-smoothing)) (lambda () (send d get-alpha))
                                         (lambda () (send d get-transformation)) (lambda () (send d get-clipping-region))))])
            (get)))
        (draw d x y)
        (for ([set (in-list (list (lambda (v) (send d set-pen v)) (lambda (v) (send d set-brush v))
                                  (lambda (v) (send d set-font v)) (lambda (v) (send d set-text-foreground v))
                                  (lambda (v) (send d set-text-background v)) (lambda (v) (send d set-text-mode v))
                                  (lambda (v) (send d set-smoothing v)) (lambda (v) (send d set-alpha v))
                                  (lambda (v) (send d set-transformation v)) (lambda (v) (send d set-clipping-region v))))]
              [v (in-list saved)])
          (set v)))
      w h))

;; code, which every score has
(define code-kind (kind 'code 'span 'voice #t (hasheq)))

;; the kinds installed, in the order packages and their info.rkt name them
(define kinds
  (delay
    (append*
     (for/list ([dir (in-list (find-relevant-directories '(score-kinds) 'all-available))])
       (define info (get-info/full dir))
       (append*
        (for/list ([entry (in-list (if info (info 'score-kinds (lambda () '())) '()))])
          (for/list ([name (in-list (cdr entry))])
            (dynamic-require (build-path dir (car entry)) name))))))))

(define (kind-ref name)
  (if (eq? name 'code)
      code-kind
      (for/first ([k (in-list (force kinds))] #:when (eq? (kind-name k) name)) k)))
(define (kind-names) (cons 'code (map kind-name (force kinds))))
