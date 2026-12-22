#lang racket/base

;; The editor for a piece of code inside a score: a small DrRacket editor, with
;; Rhombus coloring and indentation, in the user's font and color scheme.

(require racket/class racket/gui/base racket/list framework)
(provide hole-text% hole-snip% scheme-background)

(define (scheme-background)
  (color-prefs:lookup-in-color-scheme 'framework:basic-canvas-background))

;; what `#lang rhombus` tells DrRacket: key default -> value
(define language-info
  (let ([info #f])
    (lambda (key default)
      (unless info
        (set! info (with-handlers ([exn:fail? (lambda (e) (lambda (k d) d))])
                     (or (read-language (open-input-string "#lang rhombus/and_meta\n") (lambda () #f))
                         (lambda (k d) d)))))
      (info key default))))

;; on-edit : -> void                       after the text changes
;; on-leave : (or/c 'before 'after) -> bool  an arrow key ran off an end
;; on-caret : -> void                      after the caret moves
(define hole-text%
  (class (text:searching-mixin color:text%)
    (init code)
    (init-field on-edit on-leave on-caret)
    (inherit get-text insert delete last-position get-start-position get-end-position
             position-paragraph paragraph-start-position paragraph-end-position last-paragraph
             begin-edit-sequence end-edit-sequence set-position start-colorer get-keymap
             set-max-undo-history set-modified in-edit-sequence? get-character)
    (super-new)
    ;; text the colorer leaves alone (Rhombus's `:`, `|`, `,`, operators) is in
    ;; the scheme's text colour, as in DrRacket's own editors
    (define/override (default-style-name) (editor:get-default-color-style-name))

    (define ready? #f)
    (define changed? #f)
    (define (edited!)
      (when ready?
        (if (in-edit-sequence?) (set! changed? #t) (on-edit))))
    (define/augment (after-insert start len) (inner (void) after-insert start len) (edited!))
    (define/augment (after-delete start len) (inner (void) after-delete start len) (edited!))
    (define/augment (after-edit-sequence)
      (inner (void) after-edit-sequence)
      (when changed? (set! changed? #f) (on-edit)))
    (define/augment (after-set-position) (inner (void) after-set-position) (when ready? (on-caret)))

    ;; replace the text without telling anyone
    (define/public (set-code! s)
      (unless (string=? s (get-text))
        (set! ready? #f)
        (begin-edit-sequence #f)
        (delete 0 (last-position))
        (insert s 0)
        (end-edit-sequence)
        (set! changed? #f)
        (set! ready? #t)))

    ;; --- indentation ---
    (define indentation (language-info 'drracket:indentation (lambda (t pos) #f)))
    (define range-indentation (language-info 'drracket:range-indentation (lambda (t start end) #f)))
    (define (leading-spaces para)
      (define start (paragraph-start-position para))
      (let loop ([p start])
        (if (and (< p (paragraph-end-position para)) (memv (get-character p) '(#\space #\tab))) (loop (add1 p)) (- p start))))
    (define/public (indent!)
      (define from (position-paragraph (get-start-position)))
      (define to (position-paragraph (get-end-position)))
      (begin-edit-sequence)
      (define edits (and (< from to) (range-indentation this (get-start-position) (get-end-position))))
      (cond
        [edits
         (for ([e (in-list edits)] [p (in-naturals from)] #:when (<= p (last-paragraph)))
           (define start (paragraph-start-position p))
           (delete start (+ start (car e)))
           (insert (cadr e) start))]
        [else
         (for ([p (in-range from (add1 to))])
           (define n (indentation this (paragraph-start-position p)))
           (define now (leading-spaces p))
           (define start (paragraph-start-position p))
           (when (and n (not (= n now)))
             (delete start (+ start now))
             (insert (make-string n #\space) start)))
         ;; a caret in the indentation moves to the end of it
         (when (= from to (position-paragraph (get-end-position)))
           (define edge (+ (paragraph-start-position from) (leading-spaces from)))
           (when (and (= (get-start-position) (get-end-position)) (< (get-start-position) edge))
             (set-position edge)))])
      (end-edit-sequence))
    (define/public (newline!)
      (begin-edit-sequence)
      (insert "\n")
      (indent!)
      (end-edit-sequence))

    (define/override (on-char e)
      (define plain? (not (or (send e get-shift-down) (send e get-meta-down) (send e get-control-down) (send e get-alt-down))))
      (define pos (get-start-position))
      (define caret? (= pos (get-end-position)))
      (define key (send e get-key-code))
      (unless (and plain? caret?
                   (case key
                     [(left) (and (= pos 0) (on-leave 'before))]
                     [(up) (and (= 0 (position-paragraph pos)) (on-leave 'before))]
                     [(right) (and (= pos (last-position)) (on-leave 'after))]
                     [(down) (and (= (last-paragraph) (position-paragraph pos)) (on-leave 'after))]
                     [else #f]))
        (super on-char e)))

;; the program's right-click menu, which knows what is under the mouse here
    ;; (Check Syntax's arrows and links, Search in Help Desk, ...)
    (define/override (on-event e)
      (define top (program-editor))
      (define keys (and top (send top get-keymap)))
      (if (and keys (memq (send e get-event-type) '(right-down right-up)))
          (send keys handle-mouse-event top e)
          (super on-event e)))
    (define (program-editor)
      (let loop ([ed this])
        (define a (send ed get-admin))
        (cond
          [(is-a? a editor-snip-editor-admin<%>)
           (define sa (send (send a get-snip) get-admin))
           (and sa (loop (send sa get-editor)))]
          [(eq? ed this) #f]
          [else ed])))

    (let ([keys (new keymap:aug-keymap%)])
      (define (add! name proc . on)
        (send keys add-function name proc)
        (for ([k (in-list on)]) (send keys map-function k name)))
      (add! "score-code-newline" (lambda (t e) (newline!)) "return" "numpadenter")
      (add! "score-code-indent" (lambda (t e) (indent!)) "tab")
      (for ([key+proc (in-list (language-info 'drracket:keystrokes '()))] [i (in-naturals)])
        (add! (format "score-code-~a" i) (cadr key+proc) (car key+proc)))
      (send (get-keymap) chain-to-keymap keys #t))

    (insert code)
    (set-position 0)
    (let ([lexer (language-info 'color-lexer #f)])
      (when lexer
        (start-colorer racket:short-sym->style-name lexer
                       (language-info 'drracket:paren-matches racket:default-paren-matches))))
    (set-modified #f)
    (set-max-undo-history 'forever)
    (set! ready? #t)))

;; its background is the scheme's, looked up as it is drawn
(define hole-snip%
  (class editor-snip%
    (inherit get-admin get-style set-style use-style-background)
    (super-new [with-border? #f] [left-margin 3] [right-margin 3] [top-margin 2] [bottom-margin 2]
               [left-inset 0] [right-inset 0] [top-inset 0] [bottom-inset 0])
    (define shown #f)
    (define (rgb c) (list (send c red) (send c green) (send c blue)))
    (define/public (stale-scheme?) (not (equal? shown (rgb (scheme-background)))))
    (define/public (match-scheme!)
      (when (stale-scheme?)
        (define c (scheme-background))
        (set! shown (rgb c))
        (define d (new style-delta%))
        (send d set-delta-background c)
        (define a (get-admin))
        (define ed (and a (send a get-editor)))
        (if (is-a? ed pasteboard%)                ; where it is, its editor sets it
            (send ed change-style d this)
            (let ([styles (editor:get-standard-style-list)])
              (set-style (send styles find-or-create-style (send styles basic-style) d))))))
    (use-style-background #t)
    (match-scheme!)))
