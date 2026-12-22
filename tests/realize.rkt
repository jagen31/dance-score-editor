#lang racket/base

;; Realizing art for a program that prints: only the result counts.

(require rackunit rackunit/log racket/file "../chuck-audio.rkt" "../kind.rkt")

(define dir (make-temporary-file "realize~a" 'directory))
(define (program name body)
  (define f (build-path dir name))
  (display-to-file (string-append "#lang rhombus/and_meta\n\nimport:\n  tonart4 open\n\n" body) f)
  (path->string f))
(define quiet (program "quiet.rhm" "def x = 1\n"))
(define noisy (program "noisy.rhm" "println(\"RAN\")\nprintln(\"0 1 c 0 4\")\nprint(\"no newline\")\n"))
(define art "at [interval 0 1]: note c 0 4\nat [interval 1 2]: note d 0 4")

(define (result f . args) (define-values (out err) (apply f args)) (check-false err) out)

(test-case "a viewer's notes"
  (define notes (result realize-art->notes art quiet))
  (check-equal? (length notes) 2)
  (check-equal? (result realize-art->notes art noisy) notes))

(test-case "a viewer lays its notes out in 16ths, on the rows notes are on"
  (check-equal? (result (kind-proc (kind-ref 'viewer) 'realize) art quiet)
                (list (vector 0 14 4 0) (vector 4 13 4 0))))

(test-case "playback"
  ;; as the editor sends it
  (define art+ (string-append "tuning equal" "\n" art "\n" "note_to_tone"))
  (define src (result realize-art->chuck-source art+ quiet))
  (check-true (positive? (string-length src)))
  (check-equal? (result realize-art->chuck-source art+ noisy) src))

(test-case "an error is still reported"
  (define-values (out err) (realize-art->notes "no_such_art_form 1" noisy))
  (check-false out)
  (check-regexp-match #rx"no_such_art_form" err))

(delete-directory/files dir)
(exit (if (zero? (car (test-log #:display? #f #:exit? #f))) 0 1))
