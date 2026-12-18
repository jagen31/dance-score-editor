#lang racket/base

;; Scores in text files: opening one shows each `score:` block as an editor, and
;; saving writes the editors back as text, so the file never becomes WXME.

(require racket/class racket/gui/base
         (only-in "score-snip.rkt" score-snip%)
         "convert.rkt")
(provide score-text-mixin ask-for-wxme)

;; asked when the text would lose something: string -> save as WXME instead?
(define ask-for-wxme
  (make-parameter
   (lambda (problem)
     (eq? 'yes (message-box "Save as text"
                            (string-append "This program's scores can't be saved as text:\n\n" problem
                                           "\n\nSave it in DrRacket's own format instead? Nothing is lost that way.")
                            #f '(yes-no caution))))))

(define score-text-mixin
  (mixin ((class->interface text%)) ()
    (super-new)
    (inherit find-first-snip get-snip-position get-file-format get-filename is-locked? last-position
             insert delete begin-edit-sequence end-edit-sequence set-modified)

    (define/private (snips)
      (let loop ([s (find-first-snip)])
        (if s (cons s (loop (send s next))) '())))

    ;; the program as strings and scores, or #f if it isn't just those or has no
    ;; score
    (define/private (parts)
      (define ps
        (for/list ([s (in-list (snips))])
          (cond [(is-a? s string-snip%) (send s get-text 0 (send s get-count))]
                [(is-a? s score-snip%) (snip->score s)]
                [else #f])))
      (and (andmap values ps) (ormap score? ps) ps))

    ;; --- opening ---
    ;; not `after-load-file`, which another extension can keep from getting here
    (define/override (load-file [file #f] [format 'guess] [show-errors? #t])
      (define loaded? (super load-file file format show-errors?))
      (when (and loaded? (eq? 'text (get-file-format)) (not (is-locked?)))
        (show-scores!))
      loaded?)

    (define/private (show-scores!)
      (define str (get-text 0 'eof #t))
      (define ps
        (if (score-text? str)
            (with-handlers ([exn:fail? (lambda (e) '())]) (text->parts str #t))
            '()))
      (when (ormap score? ps)
        (define shown (for/list ([p (in-list ps)]) (if (string? p) p (score->snip p))))
        (begin-edit-sequence #f)
        (delete 0 (last-position))
        (for ([p (in-list shown)]) (insert p (last-position)))
        (end-edit-sequence)
        (send this set-position 0)
        (set-modified #f)
        (for ([p (in-list shown)] #:unless (string? p)) (send p refresh-all-viewers!))))

    ;; --- saving ---
    ;; A text save asks for the whole text once, flattened; while one is under way
    ;; that includes the scores.  The editors on screen are never touched.
    (define writing? #f)
    (define/override (get-text [start 0] [end 'eof] [flattened? #f] [force-cr? #f])
      (define ps (and writing? flattened? (eqv? start 0) (eq? end 'eof) (parts)))
      (if ps
          (parts->text ps)
          (super get-text start end flattened? force-cr?)))

    ;; a program with no file yet is saved as text too
    (define/private (text-save? format)
      (define temp? (box #f))
      (define name (get-filename temp?))
      (case format
        [(text) #t]
        [(same) (or (eq? 'text (get-file-format)) (not name) (unbox temp?))]
        [(copy) (eq? 'text (get-file-format))]
        [else #f]))

    (define/override (save-file [file #f] [format 'same] [show-errors? #t])
      (cond
        [(and (text-save? format) (parts))
         (unless (eq? format 'copy) (add-import!))
         (define problem (text-problem))
         (cond
           [(not problem)
            (dynamic-wind
             (lambda () (set! writing? #t))
             (lambda () (super save-file file (if (eq? format 'copy) 'copy 'text) show-errors?))
             (lambda () (set! writing? #f)))]
           ;; never a lossy file: keep the editors, in WXME
           [else (and ((ask-for-wxme) problem) (super save-file file 'standard show-errors?))])]
        [else (super save-file file format show-errors?)]))

    ;; #f if the text reads back as this very program, or what goes wrong
    (define/private (text-problem)
      (with-handlers ([exn:fail? exn-message])
        (define ps (join-strings (parts)))
        (difference ps (text->parts (parts->text ps) #t))))

    (define/private (add-import!)
      (define first-score (for/first ([s (in-list (snips))] #:when (is-a? s score-snip%)) s))
      (define where (import-insertion (super get-text 0 (get-snip-position first-score))))
      (when (pair? where) (insert (cdr where) (car where))))))
