#lang racket/base

;; The DrRacket tool: an "Insert Art" menu with the two embedded editors, plus
;; two-way conversion between art text and a score editor snip --
;;   * "selection -> editor": parse highlighted art (notes / rests / arm
;;     diagrams, optionally voiced) into a score snip; unrecognized art is kept
;;     verbatim in the snip's `pre` box, so nothing is lost.
;;   * "editor -> art": replace a selected editor snip with its emitted art.
;; Both are on the menu bar and on the editor's right-click menu.
;;
;; It also opens the scores in text files as editors (see text-files.rkt).
;;
;; Requiring the two snip modules here registers their snip classes when the
;; tool loads, so inserted editors both display and persist in saved files.

(require racket/class
         racket/gui/base
         racket/unit
         framework
         racket/pretty
         racket/string
         drracket/tool
         (only-in "emit.rkt" make-viewer-track state->score-text note-art->tracks track-max-col DEFAULT-COLS)
         (only-in "convert.rkt" read-score score->snip import-insertion)
         (only-in "chuck-audio.rkt" realize-art->notes)
         (only-in "score-snip.rkt" score-snip%)
         (only-in "dance-snip.rkt" dance-snip%)
         (only-in "text-files.rkt" score-text-mixin)
         (only-in "check-syntax.rkt" score-check-mixin))

(provide tool@)

(define (art-snip? s) (or (is-a? s score-snip%) (is-a? s dance-snip%)))

;; every editor snip in the document, in order
(define (art-snips txt)
  (let loop ([s (send txt find-first-snip)] [acc '()])
    (if s (loop (send s next) (if (art-snip? s) (cons s acc) acc)) (reverse acc))))

;; the editor snip to act on, tried several ways (the snip handles its own
;; events, so clicking it focuses it rather than range-selecting it): a
;; range-selected snip, the focused snip, the snip at/next to the caret, or the
;; sole editor in the document.
(define (selected-art-snip txt)
  (and txt
       (let ([start (send txt get-start-position)])
         (or (for/or ([c (in-list (list (send txt get-focus-snip)
                                        (send txt find-snip start 'after-or-none)
                                        (and (> start 0) (send txt find-snip start 'before-or-none))))])
               (and c (art-snip? c) c))
             (let ([all (art-snips txt)]) (and (pair? all) (null? (cdr all)) (car all)))))))

;; put the selected editor snip's art code on the clipboard
(define (copy-selected-art txt)
  (define s (selected-art-snip txt))
  (when s
    (send the-clipboard set-clipboard-string
          (send s ->art-string) (current-milliseconds))))

;; Replace a selected editor snip with text: a score with its `score ~text:`
;; block (lossless, and still text when the file is next opened), or with
;; `plain?` the music it plays, which keeps nothing of the editor's.  A dance
;; pose is its pose art either way.
(define (editor->syntax txt [given #f] #:plain? [plain? #f])
  (with-handlers ([(lambda (_) #t)
                   (lambda (e)
                     (message-box "Convert editor → syntax"
                                  (format "Error: ~a" (if (exn? e) (exn-message e) e))
                                  #f '(ok stop)))])
    (define snip (or given (and txt (selected-art-snip txt))))
    (cond
      [(not (and txt snip))
       (message-box "Convert editor → syntax"
                    "No editor found to convert. Click the editor (or select it) first."
                    #f '(ok))]
      [else
       (define pos (send txt get-snip-position snip))
       (cond
         [(not pos)
          (message-box "Convert editor → syntax" "That editor isn't in this window." #f '(ok))]
         [else
          ;; indent continuation lines to the column the snip sat at, so the
          ;; emitted syntax lines up under its `define_art ...:` (etc.)
          (define lstart (send txt line-start-position (send txt position-line pos)))
          (define indent (make-string (max 0 (- pos lstart)) #\space))
          (define block? (and (is-a? snip score-snip%) (not plain?)))
          (define raw
            (if block?
                (state->score-text (get-field tracks snip) (get-field cols snip) (get-field pre snip)
                                   (get-field post snip) (send snip reflected?) #:show-as-text? #t)
                (send snip ->art-string)))
          (define art0 (regexp-replace #rx"[ \t\r\n]+$" raw ""))
          (define art (regexp-replace* #rx"\n" art0 (string-append "\n" indent)))
          (send txt begin-edit-sequence)
          (send txt set-position pos pos)
          (send txt delete pos (add1 pos))
          (send txt insert art pos)
          (when block?
            (define where (import-insertion (send txt get-text 0 pos)))
            (when (pair? where) (send txt insert (cdr where) (car where))))
          (send txt end-edit-sequence)])])))

;; the embedding file's path (so realized art can reference the module's
;; bindings -- motifs, rewriters, etc.), or #f if unsaved
(define (module-file-of txt)
  (define fn (and txt (send txt get-filename)))
  (and fn (path? fn) (file-exists? fn) (path->string fn)))

;; replace the highlighted art with a score editor snip.  The art is kept
;; VERBATIM as a viewer track's code -- so nothing is lost (registrations, organ
;; maps, note_to_midi, references, generative forms all survive) and
;; `editor -> art -> editor` round-trips.  We also realize it through
;; `note_dumper` (the real interpreter, in a subprocess) to populate the staff
;; view; if that fails (e.g. unsaved file with references), the code is still
;; intact and the viewer's refresh will render it later.
(define (art->editor txt)
  (when txt
    (define start (send txt get-start-position))
    (define end (send txt get-end-position))
    (when (< start end)
      (define art (send txt get-text start end))
      (cond
        ;; the editor's own serialization -> rebuild the real multi-track editor,
        ;; losslessly and without a subprocess
        [(regexp-match? #px"^\\s*score(_editor)?\\b[^:\n]*:" art) (art-lang->editor txt)]
        ;; ordinary voiced music -> editable NOTES tracks (one per voice);
        ;; non-note art (manual/registration/dynamics) is kept verbatim in `pre`
        [else
         (define parsed
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (call-with-values (lambda () (note-art->tracks art)) list)))
         (cond
           [(and parsed (pair? (car parsed)))
            (send txt begin-edit-sequence)
            (send txt delete start end)
            (send txt insert (new score-snip% [tracks (list-ref parsed 0)]
                                              [cols (list-ref parsed 1)]
                                              [pre (list-ref parsed 2)]
                                              [post (list-ref parsed 3)]) start)
            (send txt end-edit-sequence)]
           ;; nothing note-shaped (generative art, references, a bare organ map)
           ;; -> keep it verbatim in a read-only viewer, nothing lost
           [else
            (define-values (tuples err) (realize-art->notes art (module-file-of txt)))
            (define vt (make-viewer-track art (if (list? tuples) tuples '())))
            (define cols (max DEFAULT-COLS (+ (track-max-col vt) 2)))
            (send txt begin-edit-sequence)
            (send txt delete start end)
            (send txt insert (new score-snip% [tracks (list vt)] [cols cols]) start)
            (send txt end-edit-sequence)])]))))

;; --- lossless round-trip via the editor's art language --------------------
;; replace a selected `score:` or `score_editor:` block with the exact editor
;; it encodes
(define (art-lang->editor txt)
  (with-handlers ([(lambda (_) #t)
                   (lambda (e) (message-box "Convert art language → editor"
                                            (format "Not a valid `score_editor:` program:\n\n~a"
                                                    (if (exn? e) (exn-message e) e))
                                            #f '(ok stop)))])
    (define start (send txt get-start-position))
    (define end (send txt get-end-position))
    (cond
      [(not (< start end))
       (message-box "Convert art language → editor" "Select the `score_editor:` program first." #f '(ok))]
      [else
       ;; only the block itself is replaced, not the space selected around it
       (define sel (send txt get-text start end))
       (define from (+ start (- (string-length sel) (string-length (string-trim sel #:right? #f)))))
       (define to (- end (- (string-length sel) (string-length (string-trim sel #:left? #f)))))
       (define snip (score->snip (read-score (string-trim sel))))
       (send txt begin-edit-sequence)
       (send txt delete from to)
       (send txt insert snip from)
       (send txt end-edit-sequence)
       ;; render the viewers' staffs now, so the editor isn't blank until the
       ;; user hits each ⟳ (needs the snip's admin, so after insert)
       (send snip refresh-all-viewers!)])))

(define (frame-mixin %)
  (class %
    (super-new)
    (inherit get-menu-bar get-definitions-text)
    (define menu (new menu% [label "Insert Art"] [parent (get-menu-bar)]))
    (new menu-item% [label "Score + dance editor"] [parent menu]
         [callback (lambda (i e)
                     (send (get-definitions-text) insert (new score-snip%)))])
    (new menu-item% [label "Dance pose (standalone)"] [parent menu]
         [callback (lambda (i e)
                     (send (get-definitions-text) insert (new dance-snip%)))])
    (new separator-menu-item% [parent menu])
    ;; `art->editor` tells a score block from plain music by itself
    (new menu-item% [label "Convert editor → syntax"] [parent menu]
         [callback (lambda (i e) (editor->syntax (get-definitions-text)))])
    (new menu-item% [label "Convert editor → plain music"] [parent menu]
         [callback (lambda (i e) (editor->syntax (get-definitions-text) #:plain? #t))])
    (new menu-item% [label "Convert selection → editor"] [parent menu]
         [callback (lambda (i e) (art->editor (get-definitions-text)))])
    (new menu-item% [label "Copy selected editor's art code"] [parent menu]
         [callback (lambda (i e) (copy-selected-art (get-definitions-text)))])))

;; add the conversions to any editor's right-click menu, offering the one that
;; fits: a selected editor snip -> its syntax (the snip's "Reflected" checkbox
;; picks lossless `score_editor:` vs lossy inlined music); other text selected
;; -> editor from art (`art->editor` auto-detects which it's reading).  Chains
;; the existing hook so the standard items are preserved.
(keymap:add-to-right-button-menu
 (let ([old (keymap:add-to-right-button-menu)])
   (lambda (menu editor event)
     (old menu editor event)
     (when (is-a? editor text%)
       (define snip (selected-art-snip editor))
       (define (sep) (new separator-menu-item% [parent menu]))
       (define (item label thunk) (new menu-item% [label label] [parent menu] [callback (lambda (i e) (thunk))]))
       (cond
         [snip
          (sep)
          (item "Convert editor → syntax" (lambda () (editor->syntax editor snip)))
          (when (is-a? snip score-snip%)
            (item "Convert editor → plain music" (lambda () (editor->syntax editor snip #:plain? #t))))]
         [(< (send editor get-start-position) (send editor get-end-position))
          (sep)
          (item "Convert selection → editor" (lambda () (art->editor editor)))]))
     (void))))

(define tool@
  (unit
    (import drracket:tool^)
    (export drracket:tool-exports^)
    (define (phase1) (void))
    ;; over Check Syntax's own extension, which is in place by now
    (define (phase2) (drracket:get/extend:extend-definitions-text score-check-mixin))
    (drracket:get/extend:extend-definitions-text score-text-mixin)
    (drracket:get/extend:extend-unit-frame frame-mixin)))
