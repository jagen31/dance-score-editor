#lang racket/base

;; Read a string field from a wxme stream the way the GUI snips' `get-str` reads
;; it from an editor-stream: `put-str` wrote the UTF-8 bytes and `put` appended a
;; NUL terminator, so strip a trailing NUL then trailing spaces (the score snip
;; pads/space-trims; see its get-str note about the NUL that once corrupted every
;; string).

(require racket/class wxme)

(provide wxme-read-string)

(define (wxme-read-string stream who)
  (define b (send stream read-bytes who))
  (define n (bytes-length b))
  (define b* (if (and (> n 0) (= 0 (bytes-ref b (sub1 n)))) (subbytes b 0 (sub1 n)) b))
  (regexp-replace #rx" +$" (bytes->string/utf-8 b* #\?) ""))
