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
         shrubbery/parse
         "art-common.rkt"
         "emit.rkt"
         "wxme-stream.rkt")

(provide reader)

(define score-readable%
  (class* object% (readable<%>)
    (init-field art)
    (define/public (read-special src line col pos)
      (datum->syntax
       #f
       (syntax->datum
        (parse-all (open-input-string art) #:source src))))
    (super-new)))

(define score-reader%
  (class* object% (snip-reader<%>)
    (define/public (read-header version stream) (void))
    (define/public (read-snip text-only? version stream)
      (define (ri) (send stream read-integer "score-snip"))
      (define (rs) (wxme-read-string stream "score-snip"))
      (define-values (tracks cols pre post reflected) (read-score-data ri rs))
      (define art (if reflected
                      (tracks->art-lang tracks cols pre post)
                      (art->block (tracks->art-string tracks pre post))))
      (if text-only?
          (string->bytes/utf-8 art)
          (new score-readable% [art art])))
    (super-new)))

(define reader (new score-reader%))
