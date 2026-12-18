#lang racket/base

;; Opening and saving text files that hold scores, as DrRacket does.

(require rackunit rackunit/log racket/class racket/gui/base racket/file racket/string framework
         "../text-files.rkt" "../convert.rkt" "../emit.rkt" (only-in "../score-snip.rkt" score-snip%))

(define definitions% (score-text-mixin (text:clever-file-format-mixin (editor:backup-autosave-mixin text:basic%))))
(define dir (make-temporary-file "scores~a" 'directory))
(define (file name) (build-path dir name))
(define (put name str) (display-to-file str (file name) #:exists 'truncate) (file name))
(define (open path) (define t (new definitions%)) (send t set-max-undo-history 'forever) (send t load-file path 'guess) t)
(define (snips t) (let loop ([s (send t find-first-snip)]) (if s (cons s (loop (send s next))) '())))
(define (scores t) (filter (lambda (s) (is-a? s score-snip%)) (snips t)))
(define (add-note! s) (hash-set! (track-data (car (get-field tracks s))) '(8 . 9) '(4 . 0)))

(define program
  "#lang rhombus/and_meta\n\nimport:\n  tonart4 open\n  score_dance_editor/score open\n\ndefine_art one:\n  at [interval 0 4]:\n    score:\n      notes melody:\n        at [interval 0 1]: note c 0 4\n  dilate 2 // after\n\ndefine_art two:\n  score:\n    notes:\n      at [interval 0 1]: note d 0 4\n")

(test-case "open, edit, save"
  (define t (open (put "a.rhm" program)))
  (define before (scores t))
  (check-equal? (length before) 2)
  (check-false (send t is-modified?))
  (check-equal? (send t get-file-format) 'text)
  (check-true (send t save-file))
  (check-equal? (file->string (file "a.rhm")) program)
  (add-note! (cadr before))
  (send t insert "// hi\n" (send t last-position))
  (check-true (send t save-file))
  (check-equal? (file->string (file "a.rhm"))
                (string-append (string-trim program "\n" #:left? #f)
                               "\n      at [interval 2 3]: note a 0 4\n      at [interval 1 2]: music_rest\n// hi\n"))
  ;; the editors themselves are left alone, and so is undo
  (check-true (andmap eq? before (scores t)))
  (check-false (send t is-modified?))
  (send t undo)
  (check-false (regexp-match? #rx"// hi" (send t get-text 0 'eof #t)))
  (check-equal? (length (scores t)) 2)
  ;; revert
  (put "a.rhm" program)
  (send t load-file (file "a.rhm") 'guess)
  (check-equal? (length (scores t)) 2)
  (send t save-file)
  (check-equal? (file->string (file "a.rhm")) program))

(test-case "save as"
  (define t (open (put "a.rhm" program)))
  (send t save-file (file "as.rhm"))
  (check-equal? (file->string (file "as.rhm")) program)
  (check-equal? (send t get-filename) (file "as.rhm")))

(test-case "a new program is text, with its import"
  (define t (new definitions%))
  (send t insert "#lang rhombus/and_meta\n\nimport:\n  tonart4 open\n\ndefine_art one:\n  ")
  (send t insert (new score-snip%))
  (send t save-file (file "new.rhm"))
  (check-false (wxme-file? (file "new.rhm")))
  (check-regexp-match #rx"import:\n  score_dance_editor/score open\n  tonart4 open" (file->string (file "new.rhm")))
  (check-equal? (length (scores (open (file "new.rhm")))) 1))

(test-case "a WXME file stays WXME, until saved as text"
  (convert-file (put "a.rhm" program) (file "w.rhm"))
  (define t (open (file "w.rhm")))
  (send t save-file)
  (check-true (wxme-file? (file "w.rhm")))
  (send t save-file (file "t.rhm") 'text)
  (check-equal? (file->string (file "t.rhm")) program))

(test-case "`~text` stays text"
  (define kept (string-replace program "  score:\n    notes:" "  score ~text ~cols 40:\n    notes:"))
  (define t (open (put "kept.rhm" kept)))
  (check-equal? (length (scores t)) 1)
  (add-note! (car (scores t)))
  (send t save-file)
  (check-regexp-match #rx"score ~text ~cols 40:" (file->string (file "kept.rhm")))
  (check-equal? (length (scores (open (file "kept.rhm")))) 1)
  ;; also by way of WXME
  (convert-file (put "kept.rhm" kept) (file "kept-w.rhm"))
  (convert-file (file "kept-w.rhm") (file "kept-t.rhm"))
  (check-equal? (file->string (file "kept-t.rhm")) kept))

(test-case "an editor's flattened text is its block"
  (define s (car (scores (open (put "a.rhm" program)))))
  (check-regexp-match #rx"^score:\n  notes melody:\n" (send (send s copy) get-text 0 1 #t))
  (check-equal? (send s get-text 0 1) ".")
  ;; lined up under where it sits, in any editor
  (define t (new text%))
  (for ([x (in-list (list "a\n  b " (send s copy) " c " (send s copy) "\nd"))]) (send t insert x (send t last-position)))
  (check-equal? (send t get-flattened-text)
                (parts->text (list "a\n  b " (snip->score s) " c " (snip->score s) "\nd")))
  (check-equal? (send t get-text) "a\n  b . c .\nd"))

(test-case "unfinished code"
  (define half (string-append program "\ndefine_art three:\n  (note c\n"))
  (define t (open (put "half.rhm" half)))
  (check-equal? (length (scores t)) 2)
  (send t save-file)
  (check-equal? (file->string (file "half.rhm")) half))

(test-case "a score that can't be shown stays as it is"
  (define bad (string-replace program "note d 0 4" "note d 0 4\n      dynamic mf"))
  (define t (open (put "bad.rhm" bad)))
  (check-equal? (length (scores t)) 1)
  (send t insert " " (send t last-position))
  (parameterize ([ask-for-wxme (lambda (p) (fail (string-append "asked: " p)))]) (send t save-file))
  (check-equal? (file->string (file "bad.rhm")) (string-append bad " ")))

(test-case "nothing is saved as text if it would be lost"
  (define t (open (put "a.rhm" program)))
  (send t insert "// " (send t get-snip-position (cadr (scores t))))
  (define asked #f)
  (parameterize ([ask-for-wxme (lambda (p) (set! asked p) #f)]) (send t save-file))
  (check-true (string? asked))
  (check-equal? (file->string (file "a.rhm")) program)
  (parameterize ([ask-for-wxme (lambda (p) #t)]) (send t save-file))
  (check-true (wxme-file? (file "a.rhm")))
  (check-equal? (length (scores (open (file "a.rhm")))) 2))

(test-case "autosave keeps everything"
  (define t (open (put "auto.rhm" program)))
  (add-note! (car (scores t)))
  (send t set-modified #t)
  (define auto (send t do-autosave))
  (check-equal? (difference (read-wxme auto) (join-strings (for/list ([s (snips t)]) (if (is-a? s score-snip%) (snip->score s) (send s get-text 0 (send s get-count)))))) #f)
  (check-equal? (send t get-file-format) 'text)
  (check-equal? (file->string (file "auto.rhm")) program))

(test-case "files without scores are left to DrRacket"
  (define t (open (put "plain.rhm" "#lang rhombus\n// score: no\n\"score\"\n")))
  (send t insert "1" (send t last-position))
  (send t save-file)
  (check-equal? (file->string (file "plain.rhm")) "#lang rhombus\n// score: no\n\"score\"\n1"))

;; the framework's timers would keep the process running
(delete-directory/files dir)
(exit (if (zero? (car (test-log #:display? #f #:exit? #f))) 0 1))
