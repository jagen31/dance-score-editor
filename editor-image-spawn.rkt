#lang racket/base

;; Render the editor PNG in a FRESH racket process.  The renderer (editor-image)
;; needs racket/gui, which can be instantiated only once per process -- and the
;; realize/scribble subprocess already holds it at another phase.  So this
;; module stays gui-free and shells the render out; the realize process requires
;; THIS module, never editor-image.

(require racket/runtime-path
         racket/file
         racket/port
         racket/string)

(provide render-editor-png)

(define-runtime-path img-module "editor-image.rkt")

(define RACKET
  (or (let ([p (build-path (let-values ([(d _n _dir?) (split-path (find-system-path 'exec-file))])
                             (if (path? d) d (current-directory)))
                           "racket")])
        (and (file-exists? p) p))
      (find-executable-path "racket")
      (for/or ([p (in-list '("/Applications/Racket v8.18/bin/racket"
                             "/usr/local/bin/racket" "/opt/homebrew/bin/racket"))])
        (and (file-exists? p) p))
      "racket"))

;; art-text -> a PNG path (rendered in a subprocess), or an error if it failed.
;; `notes-sexpr` (a string, or #f) is the caller's pre-realized viewer note
;; records `((voice start end letter acc oct) …)`; the renderer keys them onto
;; viewers by voice.  Nothing is imported here, so there is no compile-lock
;; deadlock even when this runs during the composition's own compile.
(define (render-editor-png art-text [notes-sexpr #f] [dir (find-system-path 'temp-dir)])
  (define textfile (make-temporary-file "score-editor-src-~a.txt" #f dir))
  (define outpath (make-temporary-file "score-editor-~a.png" #f dir))
  (call-with-output-file textfile #:exists 'truncate (lambda (o) (write-string art-text o)))
  (define notes-file
    (and (string? notes-sexpr)
         (let ([nf (make-temporary-file "score-editor-notes-~a.rktd" #f dir)])
           (call-with-output-file nf #:exists 'truncate (lambda (o) (write-string notes-sexpr o)))
           nf)))
  (define-values (sp out in err)
    (subprocess #f #f #f RACKET "-t" (path->string img-module) "--"
                (path->string textfile) (path->string outpath)
                (if notes-file (path->string notes-file) "")))
  (close-output-port in)
  (define o (port->string out))
  (define e (port->string err))
  (subprocess-wait sp)
  (with-handlers ([(lambda (_) #t) void]) (delete-file textfile))
  (when notes-file (with-handlers ([(lambda (_) #t) void]) (delete-file notes-file)))
  (cond
    [(and (file-exists? outpath) (> (file-size outpath) 0)) (path->string outpath)]
    [else (error 'render-editor-png "editor render failed:\n~a"
                 (let ([msg (string-trim (if (string=? (string-trim e) "") o e))])
                   (if (string=? msg "") "no output" msg)))]))
