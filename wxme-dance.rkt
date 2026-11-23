#lang racket/base

;; Headless wxme reader for the dance snip (classname "score-dance-editor:dance").
;; See wxme-score.rkt for the mechanism; this one holds a single arm-diagram pose.

(require racket/class
         wxme
         shrubbery/parse
         "art-common.rkt"
         "emit.rkt"
         "wxme-stream.rkt")

(provide reader)

(define dance-readable%
  (class* object% (readable<%>)
    (init-field art)
    (define/public (read-special src line col pos)
      (datum->syntax
       #f
       (syntax->datum
        (parse-all (open-input-string (art->block art)) #:source src))))
    (super-new)))

(define dance-reader%
  (class* object% (snip-reader<%>)
    (define/public (read-header version stream) (void))
    (define/public (read-snip text-only? version stream)
      (define (ri) (send stream read-integer "dance-snip"))
      (define (rs) (wxme-read-string stream "dance-snip"))
      (define-values (l r facing) (read-dance-data ri rs))
      (define art (dance-pose->art l r facing))
      (if text-only?
          (string->bytes/utf-8 art)
          (new dance-readable% [art art])))
    (super-new)))

(define reader (new dance-reader%))
