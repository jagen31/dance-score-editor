#lang racket/base

;; The score editor's text form: nothing is lost, and what can't be held is an error.

(require rackunit racket/file racket/class racket/string
         "../emit.rkt" "../convert.rkt" (only-in "../score-snip.rkt" score-snip%))

(define (mk type voice data #:oct [oct 0] #:rows [rows #f] #:top [top 0])
  (define t (track type voice (make-hash data) oct (or rows 17)))
  (set-track-top! t top)
  t)
(define (viewer code muted) (mk 'viewer "" (list (cons 'code code) (cons 'muted muted) (cons 'notes '()))))

(define tricky
  (list (mk 'notes "melody" '(((0 . 12) . (4 . 0)) ((0 . 10) . (4 . 1)) ((4 . -3) . (1 . -2))) #:oct 2 #:rows 34 #:top -11)
        (mk 'notes "" '() #:oct -1)
        (mk 'dance "" (list (cons 0 (vector 6 6 'towards)) (cons 9 (vector 4.5 10 'left))))
        (mk 'juggle "" (list (cons 0 (vector 'sides 'right 'cross)) (cons 2 (vector 'left_over_right 'right 'hold))))
        (mk 'code "bass" (list (cons 0 (vector 3 "motif_1 // why\nat [voice a]:\n  b"))
                               (cons 8 (vector 1 ""))
                               (cons 12 (vector 1 "strudel \"\\\"bd\\\".s()\""))))
        (viewer "one\ntwo\n// later: three" #t)
        (viewer "music:" #f)              ; unfinished
        (viewer "// only a comment" #f)
        (viewer "" #f)))

(define (round-trip reflected)
  (define text (state->score-text tricky 99 "tempo 100" "a\n\nb" reflected))
  (define-values (tracks cols pre post r) (score-text->state text))
  (check-equal? cols 99) (check-equal? pre "tempo 100") (check-equal? post "a\n\nb") (check-equal? r reflected)
  (for ([a tricky] [b tracks])
    (check-equal? (track-voice a) (track-voice b))
    (check-equal? (list (track-oct a) (track-rows a) (track-top a)) (list (track-oct b) (track-rows b) (track-top b)))
    (check-equal? (for/hash ([(k v) (track-data a)]) (values k v)) (for/hash ([(k v) (track-data b)]) (values k v))))
  (check-equal? (state->score-text tracks cols pre post r) text))
(test-case "every kind of track" (round-trip #f) (round-trip #t))

(test-case "the same notes print the same way"
  (define cells '((0 . 12) (0 . 10) (0 . 8) (4 . 9) (4 . 3)))
  (define (text ks) (state->score-text (list (mk 'notes "" (for/list ([k ks]) (cons k '(2 . 0))))) 16 "" "" #f))
  (check-equal? (text cells) (text (reverse cells))))

(define (bad rx text) (check-exn rx (lambda () (score-text->state text))))
(test-case "what the editor can't hold is an error"
  (bad #rx"can't hold this: dynamic mf" "score:\n  notes:\n    dynamic mf")
  (bad #rx"no column for beat" "score:\n  notes:\n    at [interval 0 1/3]: note c 0 4")
  (bad #rx"two `notes` items in the same place" "score:\n  notes:\n    at [interval 0 1]: note c 0 4\n    at [interval 0 2]: note c 1 4")
  (bad #rx"unknown option ~color" "score:\n  notes ~color 3:\n    .")
  (bad #rx"not a `score:`" "music:\n  note c 0 4"))

(test-case "a kind of track that isn't installed is kept as it was written"
  (define text "score:\n  drums kit ~loud:\n    at [interval 0 1]: hit snare\n  notes:\n    at [interval 0 1]: note c 0 4\n")
  (define-values (tracks cols pre post reflected) (score-text->state text))
  (check-equal? (state->score-text tracks cols pre post reflected) text))

(test-case "dance and juggle"
  (define (again text)
    (define-values (tracks cols pre post reflected) (score-text->state text))
    (state->score-text tracks cols pre post reflected))
  ;; the facing used to go outside the interval
  (check-equal? (again "score:\n  dance:\n    at [facing left]: at [interval 0 0.25]: arm_diagram 12 3\n")
                "score:\n  dance:\n    at [interval 0 0.25]: at [facing left]: arm_diagram 12 3\n")
  (define juggle "score:\n  juggle:\n    at [interval 0 0.25]:\n      arms sides\n      throw left cross\n    at [interval 0.25 0.5]: arms left_over_right\n")
  (check-equal? (again juggle) juggle))

(define dir (make-temporary-file "score~a" 'directory))
(define (file name) (build-path dir name))
(define (put name str) (display-to-file str (file name) #:exists 'truncate) (file name))

(define program
  "#lang rhombus/and_meta\n\nimport:\n  tonart4 open\n  score_dance_editor/score open\n\n// before\ndefine_art one:\n  at [interval 0 4]:\n    score:\n      notes melody:\n        at [interval 0 1]: note c 0 4\n      viewer ~muted:\n        two\n        // last\n  dilate 2 // after\n\ndefine_art two:\n  score:\n    .\n")

(test-case "text to editors and back"
  (convert-file (put "a.rhm" program) (file "b.rhm"))
  (check-true (wxme-file? (file "b.rhm")))
  (convert-file (file "b.rhm") (file "c.rhm"))
  (check-equal? (file->string (file "c.rhm")) program))

(test-case "the import is added once"
  (define no-import (string-replace program "  score_dance_editor/score open\n" ""))
  (convert-file (put "d.rhm" no-import) (file "e.rhm"))
  (convert-file (file "e.rhm") (file "f.rhm"))
  (check-equal? (length (regexp-match* #rx"score_dance_editor/score open" (file->string (file "f.rhm")))) 1))

(test-case "nothing is written when something would be lost"
  (define (refuses rx in out)
    (check-exn rx (lambda () (convert-file in out)))
    (check-false (regexp-match? #rx"score-convert" (format "~a" (directory-list dir)))))
  (refuses #rx"already exists" (file "a.rhm") (file "b.rhm"))
  (refuses #rx"comment the editor can't hold: .*lost me"
           (put "g.rhm" (string-replace program "    score:\n      notes" "    score:\n      // lost me\n      notes")) (file "h.rhm"))
  (check-false (file-exists? (file "h.rhm")))
  (refuses #rx"no score editors" (put "i.rhm" "#lang rhombus\n1\n") (file "j.rhm")))

(delete-directory/files dir)
