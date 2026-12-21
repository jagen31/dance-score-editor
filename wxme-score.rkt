#lang racket/base

;; Headless wxme reader for the score snip (classname "score-dance-editor:score").
;;
;; Outside DrRacket -- when a composition is compiled or loaded in the render
;; subprocess -- the GUI snip class is absent, so the wxme reader resolves the
;; snip through this module instead (wired up in wxme.rkt).  `read-snip`
;; reconstructs the tracks from the stream and returns a `readable<%>` whose
;; `read-special` emits the same Art-4 shrubbery the DrRacket snip does.

(require racket/class
         wxme
         "art-common.rkt"
         "emit.rkt"
         "source-map.rkt"
         (only-in shrubbery/lex current-lexer-source)
         "wxme-stream.rkt")

(provide reader)

(define score-readable%
  (class* object% (readable<%>)
    (init-field emit tracks)
    (define/public (read-special src line col pos)
      (read-art emit tracks
                (lambda (n offset)
                  ;; the shrubbery reader asks for a snip without saying whose it
                  ;; is, but it says what it is reading
                  (values (or src (current-lexer-source)) line col
                          (and pos (add1 (encode-position (sub1 pos) n offset)))))))
    (super-new)))

(define score-reader%
  (class* object% (snip-reader<%>)
    (define/public (read-header version stream) (void))
    (define/public (read-snip text-only? version stream)
      (define (ri) (send stream read-integer "score-snip"))
      (define (rs) (wxme-read-string stream "score-snip"))
      (define-values (tracks cols pre post reflected) (read-score-data ri rs))
      (define (emit tracks)
        (if reflected
            (tracks->art-lang tracks cols pre post)
            (art->block (tracks->art-string tracks pre post))))
      (if text-only?
          (string->bytes/utf-8 (emit tracks))
          (new score-readable% [emit emit] [tracks tracks])))
    (super-new)))

(define reader (new score-reader%))
