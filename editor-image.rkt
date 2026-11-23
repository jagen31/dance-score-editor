#lang racket/base

;; Render a score editor to a PNG from its `score_editor:` art-language text --
;; the picture the scribble realizer drops in when a program forgets to call
;; `editor_to_music`.  Each viewer's staff is populated from note records the
;; caller PRE-REALIZED and hands over (see score_editor.rhm `editor_image`),
;; keyed by voice -- so this never re-imports the composition (which would
;; deadlock on the compile lock during the program's own compile).
;;
;; racket/gui (via score-snip) can be instantiated only once per process, so
;; this runs in its OWN process via the `main` submodule; `editor-image-spawn`
;; shells out to it.  Do not require this from the realize/scribble process.

(require racket/class
         racket/draw
         "emit.rkt"
         "score-snip.rkt")

(provide render-editor-png-to)

;; records : (listof (list voice-string start end letter-symbol acc oct))
;; -> replace each viewer track's staff with the records matching its voice
(define (viewers-with-notes tracks records)
  (define by-voice (make-hash))
  (for ([r (in-list records)])
    (hash-update! by-voice (car r)
                  (lambda (l) (cons (list->vector (cdr r)) l)) '()))
  (for/list ([t (in-list tracks)])
    (cond
      [(eq? (track-type t) 'viewer)
       (define tuples (reverse (hash-ref by-voice (track-voice t) '())))
       (cond
         [(null? tuples) t]
         [else
          (define vt (make-viewer-track (hash-ref (track-data t) 'code "") tuples))
          (set-track-voice! vt (track-voice t))
          vt])]
      [else t])))

;; render `art-text`'s editor into the PNG `outpath`; `notes-file` (or #f) holds
;; the pre-realized viewer note records as a single read-able list
(define (render-editor-png-to art-text outpath [notes-file #f])
  (define records
    (if (and notes-file (file-exists? notes-file))
        (with-handlers ([(lambda (_) #t) (lambda (_) '())])
          (call-with-input-file notes-file read))
        '()))
  (define-values (tracks cols pre post) (art-lang->tracks art-text))
  (define snip (new score-snip%
                    [tracks (viewers-with-notes tracks records)]
                    [cols cols] [pre pre] [post post]))
  (define wb (box 0.0)) (define hb (box 0.0))
  (send snip get-extent #f 0 0 wb hb)
  (define w (max 1 (inexact->exact (ceiling (unbox wb)))))
  (define h (max 1 (inexact->exact (ceiling (unbox hb)))))
  (define bmp (make-bitmap w h))
  (define bdc (new bitmap-dc% [bitmap bmp]))
  (send bdc set-smoothing 'aligned)
  (send snip draw bdc 0 0 0 0 w h 0 0 'no-caret)
  (send bmp save-file outpath 'png))

(module+ main
  (require racket/file)
  (define args (current-command-line-arguments))
  ;; <textfile> <outpath> [<notes-file>]
  (define nf (and (> (vector-length args) 2)
                  (not (string=? (vector-ref args 2) ""))
                  (vector-ref args 2)))
  (render-editor-png-to (file->string (vector-ref args 0)) (vector-ref args 1) nf))
