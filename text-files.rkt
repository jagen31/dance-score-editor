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
             get-start-position get-end-position find-snip get-focus-snip
             get-text get-flattened-text insert delete begin-edit-sequence end-edit-sequence set-modified)

    (define/private (snips)
      (let loop ([s (find-first-snip)])
        (if s (cons s (loop (send s next))) '())))

    ;; an arrow key moves into a score's code as it would into more of the program
    (define/override (on-char e)
      (define pos (get-start-position))
      (define (score where) (let ([s (find-snip pos where)]) (and s (is-a? s score-snip%) s)))
      (define score+side
        (and (not (get-focus-snip)) (= pos (get-end-position))
             (not (or (send e get-shift-down) (send e get-meta-down) (send e get-control-down) (send e get-alt-down)))
             (case (send e get-key-code)
               [(right) (cons (score 'after-or-none) 'start)]
               [(left) (cons (score 'before-or-none) 'end)]
               [else #f])))
      (unless (and score+side (car score+side) (send (car score+side) enter-code! (cdr score+side)))
        (super on-char e)))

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
      (when loaded?
        (if (and (eq? 'text (get-file-format)) (not (is-locked?)))
            (show-scores!)
            ;; a viewer's drawn notes aren't saved; it's realized from its code
            (for ([s (in-list (snips))] #:when (is-a? s score-snip%)) (send s refresh-all-viewers!))))
      loaded?)

    (define/private (show-scores!)
      (define str (get-flattened-text))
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
    ;; A text file gets the flattened text, where an editor is its `score:` block
    ;; (see score-snip.rkt).  The editors on screen are never touched.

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
           [(not problem) (super save-file file (if (eq? format 'copy) 'copy 'text) show-errors?)]
           ;; never a lossy file: keep the editors, in WXME
           [else (and ((ask-for-wxme) problem) (super save-file file 'standard show-errors?))])]
        [else (super save-file file format show-errors?)]))

    ;; #f if the text reads back as this very program, or what goes wrong
    (define/private (text-problem)
      (with-handlers ([exn:fail? exn-message])
        (difference (join-strings (parts)) (text->parts (get-flattened-text) #t))))

    (define/private (add-import!)
      (define first-score (for/first ([s (in-list (snips))] #:when (is-a? s score-snip%)) s))
      (define where (import-insertion (get-text 0 (get-snip-position first-score))))
      (when (pair? where) (insert (cdr where) (car where))))))
