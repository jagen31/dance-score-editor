#lang racket/base

;; A score in a WXME file: saved as its text, read back exactly, and files
;; saved before that still open

(require rackunit racket/class racket/gui/base racket/file racket/runtime-path framework
         "../emit.rkt" "../text-files.rkt" (only-in "../score-snip.rkt" score-snip%))

(preferences:low-level-put-preferences (lambda (names vals) (void)))

(define-runtime-path v10 "score-v10.wxme")
(define program% (score-text-mixin (text:clever-file-format-mixin text:basic%)))

(define (open f)
  (define p (new program%))
  (send p load-file f 'standard)
  p)
(define (score-of p)
  (let loop ([s (send p find-first-snip)]) (if (is-a? s score-snip%) s (loop (send s next)))))
(define (codes s) (for/list ([n (in-range 3)]) (send (send s code-editor n) get-text)))

;; opening realizes its viewer, which writes a module beside the file
(define dir (make-temporary-directory))
(define old (open (let ([f (build-path dir "score.rhm")]) (copy-file v10 f) f)))

(test-case "a score saved before scores were saved as text"
  (define text (send old get-flattened-text))
  (for ([part (in-list '("score_editor ~cols 40:" "notes melody ~octave 1 ~rows 20 ~top -2:" "note e 0 5"
                         "dance:" "arm_diagram 12 3" "juggle:" "arms left_over_right" "code bass:" "viewer ~muted:"
                         "theme_1" "tempo 100"))])
    (check-regexp-match (regexp-quote part) text))
  (check-equal? (codes (score-of old)) '("\nmotif_1  \n  quantize 0.25" "x // ×" "theme_1")))

(test-case "saved and opened again, nothing changes"
  (define f (build-path dir "again.rhm"))
  (send old save-file f 'standard)
  (define again (open f))
  (check-equal? (send again get-flattened-text) (send old get-flattened-text))
  (check-equal? (codes (score-of again)) (codes (score-of old))))

(test-case "what DrRacket's background check reads"
  (define t (make-track 'code))
  (hash-set! (track-data t) 0 (vector 4 "\n  a  "))
  (define out '())
  (write-score-data (lambda (n) (set! out (cons n out))) (lambda (s) (set! out (cons s out)))
                    (list t) 20 "\npre" "" #f)
  (define in (reverse out))
  (define (next) (begin0 (car in) (set! in (cdr in))))
  (define-values (tracks cols pre post reflected) (read-score-data next next))
  (check-equal? (vector-ref (hash-ref (track-data (car tracks)) 0) 1) "\n  a  ")
  (check-equal? (list cols pre post reflected) '(20 "\npre" "" #f)))
