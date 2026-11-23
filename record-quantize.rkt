#lang racket/base

;; Turning a live MIDI take into grid notes.
;;
;; A take is a list of raw events (vector status note velocity ms), ms measured
;; from the count-in DOWNBEAT (time 0; slightly negative = struck a hair early),
;; recorded against a tempo in BPM.  The grid is the score editor's: one column =
;; a 16th note.  `quantize-take` returns (listof (vector midi-note col len)) --
;; onset column and length in columns -- sorted by onset.
;;
;; ONSETS snap to the nearest 16th.  Position is kept relative to the downbeat,
;; so a leading rest survives.  An onset more than half a 16th BEFORE the
;; downbeat is noodling during the count-in and is dropped.
;;
;; LENGTHS.  A player's release is far sloppier than their attack -- you let go
;; early to move your hand, or late because the next key is already down -- so
;; rounding each release on its own gives nonsense (a quarter in a line of
;; quarters comes out as a dotted eighth, or as a 16th plus a rest).  Instead a
;; note's length is read against the NEXT ATTACK: the next note or chord to start
;; after it, in any voice.
;;  - Released close to the next attack -- from a little before it to a 16th
;;    after it -> the note lasts exactly until that attack (legato).  "A little
;;    before" scales with the distance to the next attack: the silence may be up
;;    to 60% of it, at most a dotted eighth.  So a detached quarter in a line of
;;    quarters is a quarter, while a short stab before a long gap is not.
;;  - Released well before it -> the note's own length, snapped to a common value
;;    (16th, 8th, dotted 8th, quarter, dotted quarter, half, dotted half, whole;
;;    longer = whole beats), nudged up a little because releases run early.  The
;;    gap becomes a rest.  Snapping never pushes such a note over the next attack.
;;  - Held well past it -> a sustained note under what follows (its own snapped
;;    length), e.g. a bass note held under a melody.
;; A note still held when recording stops ends at the stop (`stop-ms`).

(require (only-in racket/list remove-duplicates))
(provide quantize-take)

(define LENGTHS '(1 2 3 4 6 8 12 16))   ; common note values, in 16ths

;; nearest common length (in 16ths) to a raw length in columns
(define (snap-len x)
  (define y (+ x 0.25))
  (if (> y 16)
      (* 4 (max 4 (inexact->exact (round (/ y 4)))))
      (for/fold ([best 1]) ([c (in-list LENGTHS)])
        (if (< (abs (- c y)) (abs (- best y))) c best))))

;; raw events -> (listof (vector note on-ms off-ms)).  FIFO per pitch: a note-on
;; pushes its onset; a note-off pops the OLDEST open onset for that pitch (a
;; single slot per pitch lost the real duration whenever a pitch repeated or
;; overlapped before its off arrived).  Notes still open end at `stop-ms`.
(define (pair-events events stop-ms min-ms)
  (define open (make-hash))     ; note -> list of open onset ms, oldest first
  (define pairs '())
  (for ([ev (in-list events)])
    (define hi (bitwise-and (inexact->exact (round (vector-ref ev 0))) #xF0))
    (define note (inexact->exact (round (vector-ref ev 1))))
    (define vel (vector-ref ev 2)) (define ms (vector-ref ev 3))
    (cond
      [(and (= hi #x90) (> vel 0))
       (hash-update! open note (lambda (q) (append q (list ms))) '())]
      [(or (= hi #x80) (and (= hi #x90) (= vel 0)))
       (define q (hash-ref open note '()))
       (when (pair? q)
         (hash-set! open note (cdr q))
         (set! pairs (cons (vector note (car q) ms) pairs)))]))
  (for* ([(note q) (in-hash open)] [on (in-list q)])
    (set! pairs (cons (vector note on (max stop-ms (+ on min-ms))) pairs)))
  pairs)

(define (quantize-take events bpm stop-ms)
  (define ms/col (/ (/ 60000.0 bpm) 4))          ; a 16th at this tempo
  (define qs                                      ; (vector note qon raw-end), columns
    (for*/list ([pp (in-list (pair-events events stop-ms ms/col))]
                [qon (in-value (inexact->exact (round (/ (vector-ref pp 1) ms/col))))]
                #:when (>= qon 0))
      (vector (vector-ref pp 0) qon (/ (vector-ref pp 2) ms/col))))
  (define onsets (sort (remove-duplicates (map (lambda (q) (vector-ref q 1)) qs)) <))
  (define (next-onset c) (for/first ([o (in-list onsets)] #:when (> o c)) o))
  (sort
   (for/list ([q (in-list qs)])
     (define qon (vector-ref q 1)) (define raw-end (vector-ref q 2))
     (define nx (next-onset qon))
     (define len
       (max 1
            (cond
              [(and nx (>= raw-end (- nx (min 3 (* 0.6 (- nx qon))))) (<= raw-end (+ nx 1)))
               (- nx qon)]
              [else
               (define l (snap-len (- raw-end qon)))
               (if (and nx (> (+ qon l) nx) (<= raw-end nx)) (- nx qon) l)])))
     (vector (vector-ref q 0) qon len))
   (lambda (a b) (or (< (vector-ref a 1) (vector-ref b 1))
                     (and (= (vector-ref a 1) (vector-ref b 1)) (< (vector-ref a 0) (vector-ref b 0)))))))
