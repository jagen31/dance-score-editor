#lang racket/base

;; Audio for the score editor.
;;
;; IMPORTANT DESIGN CONSTRAINT: keep the heavy Art-4 machinery OUT of DrRacket's
;; own process.  Realizing art compiles Rhombus (pulling in tonart4 + programmart
;; + facade + the compiler) -- doing that in-process leaves that whole stack
;; resident in DrRacket, which bloats and slows the editor for the rest of the
;; session (and makes it feel like "the snip is just slow to have around").  So:
;;
;;   * The snip module only ever requires `programmart/private/chuck-emit` -- a
;;     tiny racket/base helper (note maths + ChucK string emission).  Merely
;;     having a snip in the file costs nothing.
;;   * A note BLIP builds a ChucK string directly (no realize) and plays it.
;;   * PLAY realizes `pre + music + post` in a THROWAWAY `racket` SUBPROCESS that
;;     prints the ChucK source and exits -- so the compiler never touches
;;     DrRacket.  It costs ~1s of subprocess startup, but DrRacket stays light.
;;   * Every ChucK program is a one-shot `chuck file.ck` (self-terminating); a new
;;     play/blip kills the previous one.  No persistent VM to orphan or clean up.
;;
;; If `chuck`/`racket` aren't found, the corresponding path is a silent no-op.
;; MIDI needs a receiver on "IAC Driver Bus 1"; the SawOsc (tone) path is audible
;; straight out of ChucK.

(require racket/system racket/file racket/string racket/port
         wxme
         "wxme.rkt"  ; registers the score/dance snip readers for headless decode
         (lib "programmart/private/chuck-emit.rkt"))

(provide note->freq note->midi chuck-source IAC-DEVICE
         chuck-available? play-chuck-source! stop-audio!
         realize-art->chuck-source
         midi-input-ports start-midi-record! stop-midi-record!)

(define CHUCK (or (find-executable-path "chuck")
                  (for/or ([p (in-list '("/usr/local/bin/chuck" "/opt/homebrew/bin/chuck"))])
                    (and (file-exists? p) p))))
(define (chuck-available?) (and CHUCK #t))


;; the `racket` binary -- a sibling of the running executable's dir (works when
;; DrRacket and racket share a bin/), else PATH, else a known install location.
(define RACKET
  (or (let ([p (build-path (let-values ([(d _n _dir?) (split-path (find-system-path 'exec-file))])
                             (if (path? d) d (current-directory)))
                           "racket")])
        (and (file-exists? p) p))
      (find-executable-path "racket")
      (for/or ([p (in-list '("/Applications/Racket v8.18/bin/racket"
                             "/usr/local/bin/racket" "/opt/homebrew/bin/racket"))])
        (and (file-exists? p) p))))

;; drain a pipe in the background so a full buffer can't stall a chuck process.
;; STOP at eof: `read-line` returns an eof object there, which is TRUTHY -- a
;; `when`/`unless` on the raw result loops forever reading eof (a 100%-CPU spin
;; that accumulates one thread per chuck process).  Test eof explicitly.
(define (drain p)
  (thread (lambda ()
            (let loop ()
              (define l (with-handlers ([(lambda (_) #t) (lambda (_) eof)]) (read-line p)))
              (unless (eof-object? l) (loop))))))

;; --- one-shot ChucK playback --------------------------------------------
(define current (box #f))   ; the currently-playing chuck process's control proc
(define (stop-audio!)
  (define ctl (unbox current))
  (when ctl (with-handlers ([(lambda (_) #t) void]) (ctl 'kill)))
  (set-box! current #f))

;; Play a ready ChucK program, cancelling any prior playback.
(define (play-chuck-source! src)
  (stop-audio!)
  (when (and CHUCK (string? src) (not (string=? src "")))
    (with-handlers ([(lambda (_) #t) void])
      (define f (make-temporary-file "score-editor-~a.ck"))
      (call-with-output-file f #:exists 'truncate
        (lambda (o) (write-string src o)))
      (define res (process* CHUCK (path->string f)))
      (close-output-port (list-ref res 1))
      (drain (list-ref res 0)) (drain (list-ref res 3))
      (set-box! current (list-ref res 4))
      (thread (lambda () (sleep 4)
                (with-handlers ([(lambda (_) #t) void]) (delete-file f)))))))

;; --- realize in a subprocess --------------------------------------------
(provide realize-art->notes)

;; Run a fresh `racket` that realizes `art-string` through `realizer` and prints
;; the (string) result -- so DrRacket never loads the compiler.  Returns
;; (values out #f) with the printed text, or (values #f error-message) whose
;; message quotes the generated art with line numbers (so a typo in a box is easy
;; to find).
;; `module-file` (or #f): the path of the DrRacket file embedding the snip.  When
;; given, the temp module also `import`s it `open`, so the art can reference the
;; surrounding module's exported bindings (a `theme` rewriter, etc.).  The file
;; must EXPORT what you reference, must be SAVED, and importing it re-runs its body.

;; The indented lines under a saved composition's own `import:` block (verbatim),
;; from a text or a WXME file (there, the text before the first snip), or
;; '() if the file declares none / can't be read.  The realize driver inherits
;; these, so it sees exactly the vocabulary the composition uses -- any custom art
;; object included -- without this file enumerating a fixed set.
(define (composition-import-lines module-file)
  (with-handlers ([(lambda (_) #t) (lambda (_) '())])
    (define header
      (call-with-input-file module-file
        (lambda (in)
          (define p (if (is-wxme-stream? in) (wxme-port->port in) in))
          (let loop ([acc '()])
            (define c (read-char-or-special p))
            (if (char? c) (loop (cons c acc)) (list->string (reverse acc)))))))
    (let loop ([ls (string-split header "\n" #:trim? #f)] [in? #f] [acc '()])
      (cond
        [(null? ls) (reverse acc)]
        [(not in?) (loop (cdr ls) (regexp-match? #rx"^import:" (car ls)) acc)]
        [(regexp-match? #rx"^[ \t]" (car ls)) (loop (cdr ls) #t (cons (car ls) acc))]
        [(string=? (string-trim (car ls)) "") (loop (cdr ls) #t acc)]
        [else (reverse acc)]))))

;; printed just before the result, since the program may print things of its own
(define RESULT "--- score-dance-editor result ---")

(define (run-realize art-string realizer [module-file #f])
  (define has-file (and module-file (file-exists? module-file)))
  (define comp-imports (if has-file (composition-import-lines module-file) '()))
  (define import-block
    (cond
      ;; a saved composition declares its own vocabulary -- inherit it, and add
      ;; only the realizer module (playback's concern, not the composition's).
      [(pair? comp-imports)
       (list* "  lib(\"programmart/audio.rhm\") open"
              "  lib(\"score_dance_editor/score_editor.rhm\") open:"
              "    only: editor_to_music"
              comp-imports)]
      ;; ad-hoc art with no saved file: the built-in editor vocabulary.
      [else
       (list "  lib(\"tonart4/main.rhm\") open"
             "  lib(\"programmart/audio.rhm\") open"
             "  lib(\"score_dance_editor/score_editor.rhm\") open")]))
  (define file-lines
    (append (list "#lang rhombus/and_meta" "import:")
            import-block
            (if has-file (list (format "  file(~s) open" module-file)) '())
            (list (string-append "def result = realize " realizer ":"))
            (for/list ([l (in-list (string-split art-string "\n"))]) (string-append "  " l))
            (list "  editor_to_music")
            (list (format "println(~s)" RESULT) "println(result)")))
  (define (numbered)
    (string-join (for/list ([l (in-list file-lines)] [i (in-naturals 1)]) (format "~a| ~a" i l)) "\n"))
  (cond
    [(not RACKET) (values #f "could not find the `racket` executable")]
    [else
     (with-handlers ([(lambda (_) #t)
                      (lambda (e) (values #f (if (exn? e) (exn-message e) (format "~a" e))))])
       ;; Run the child in a WRITABLE directory.  Realizers with file side effects
       ;; (danceart renders poses into a relative `dance-figures/`, the strudel
       ;; realizer into `strudel-figures/`) resolve those against the child's cwd;
       ;; DrRacket launched from Finder has cwd `/`, so a relative dir becomes
       ;; `/dance-figures` and make-directory fails read-only.  Use the saved
       ;; composition's own directory (where those figures belong -- next to the
       ;; piece), falling back to the temp dir for ad-hoc art with no file.  The
       ;; temp module lives there too, so a relative import the composition
       ;; declared (e.g. "../sibling.rhm") resolves from the same place it would.
       (define wd
         (or (and has-file
                  (let-values ([(d _n _dir?) (split-path module-file)]) (and (path? d) d)))
             (find-system-path 'temp-dir)))
       (define tmp (make-temporary-file "score-realize-~a.rhm" #f wd))
       (call-with-output-file tmp #:exists 'truncate
         (lambda (o) (for ([l (in-list file-lines)]) (write-string l o) (write-string "\n" o))))
       ;; When the art comes from a saved DrRacket file, that file embeds our
       ;; score/dance snips -- reading it needs the snip classes registered, so
       ;; preload the collection (`-l`) before running the temp module (`-t`).
       (define res
         (parameterize ([current-directory wd])
           (if has-file
               (process* RACKET "-l" "score_dance_editor/main" "-t" (path->string tmp))
               (process* RACKET (path->string tmp)))))
       (close-output-port (list-ref res 1))
       (define out (port->string (list-ref res 0)))
       (define errtext (port->string (list-ref res 3)))
       ((list-ref res 4) 'wait)
       (define code ((list-ref res 4) 'exit-code))
       (with-handlers ([(lambda (_) #t) void]) (delete-file tmp))
       (cond
         [(eqv? code 0)
          (define result (cadr (regexp-match (string-append "^.*" (regexp-quote RESULT) "\n(.*)$") out)))
          (values (regexp-replace #rx"\n+$" result "") #f)]
         [else
          (define clean (regexp-replace* (regexp (regexp-quote (path->string tmp)))
                                         (if (string=? (string-trim errtext) "") out errtext) "art"))
          (values #f (string-append (string-trim clean) "\n\n--- realized art ---\n" (numbered)))]))]))

;; Realize art to ChucK source (music_chuck).  `module-file` (optional): import the
;; embedding module so the art can see its bindings (see `run-realize`).
(define (realize-art->chuck-source art-string [module-file #f])
  (run-realize art-string "music_chuck" module-file))

;; Realize art to a list of notes (note_dumper): each is a
;; (vector start end letter-symbol accidental octave).  For a read-only viewer.
(define (realize-art->notes art-string [module-file #f])
  (define-values (out err) (run-realize art-string "note_dumper" module-file))
  (cond
    [err (values #f err)]
    [else
     (values
      (for/list ([ln (in-list (string-split out "\n"))]
                 #:when (not (string=? (string-trim ln) "")))
        (define p (string-split (string-trim ln)))
        (vector (string->number (list-ref p 0)) (string->number (list-ref p 1))
                (string->symbol (list-ref p 2))
                (string->number (list-ref p 3)) (string->number (list-ref p 4))))
      #f)]))


;; --- MIDI input recording (rtmidi: in-process CoreMIDI, no pipe/pty) ------
;; rtmidi hands each incoming message to a callback the instant it arrives, so
;; nothing is dropped or mangled the way the old ChucK-stdout-over-a-pty path
;; was.  Loaded LAZILY: if rtmidi's native lib isn't built, recording is simply
;; unavailable (midi-input-ports -> '(), start-midi-record! -> #f) and the rest
;; of the editor is unaffected.
(define (rtmidi-fn name)
  (with-handlers ([(lambda (_) #t) (lambda (_) #f)]) (dynamic-require 'rtmidi name)))
(define rtmidi-make-in (rtmidi-fn 'make-rtmidi-in))
(define rtmidi-ports*  (rtmidi-fn 'rtmidi-ports))
(define rtmidi-open!   (rtmidi-fn 'rtmidi-open-port))
(define rtmidi-close!  (rtmidi-fn 'rtmidi-close-port))
(define (midi-available?) (and rtmidi-make-in rtmidi-ports* rtmidi-open! #t))

;; the MIDI INPUT ports rtmidi sees: a list of (cons index name).  '() if rtmidi
;; is unavailable or there are none.
(define (midi-input-ports)
  (cond
    [(not (midi-available?)) '()]
    [else
     (with-handlers ([(lambda (_) #t) (lambda (_) '())])
       (define in (rtmidi-make-in))
       (for/list ([n (in-list (rtmidi-ports* in))] [i (in-naturals)]) (cons i n)))]))

;; a running recorder: the open rtmidi-in, its reader thread, the collected
;; events (reversed; each (vector status note velocity ms)) and a running flag.
(struct recorder (in thd events running))

;; start listening on `port` (an input index); returns a recorder, or #f.  Time
;; ZERO is the moment this is called -- the count-in downbeat -- NOT the first
;; note.  The first note's offset is the wall-clock gap from that downbeat, so an
;; intentional leading rest is preserved; everything after it is placed by RtMidi's
;; own inter-event deltas (first delta = 0), which keep fast passages tight
;; regardless of how fast we drain the port.
(define (start-midi-record! port [t0* #f])
  (and (midi-available?)
    (with-handlers ([(lambda (_) #t) (lambda (_) #f)])
      (define in (rtmidi-make-in))
      (rtmidi-open! in port)
      (define evbox (box '()))
      (define running (box #t))
      ;; time 0 = the downbeat: `t0*` (a current-inexact-milliseconds value) when the
      ;; caller schedules it -- the port is then opened EARLY, during the count-in, so
      ;; a note played a hair before the downbeat still lands (at a small negative
      ;; time) -- else now.
      (define t0 (or t0* (current-inexact-milliseconds)))
      (define base (box #f))            ; ms from t0 to the first message (leading rest)
      (define acc (box 0.0))            ; accumulated RtMidi seconds since first message
      (define thd
        (thread (lambda ()
                  (let loop ()
                    (when (unbox running)
                      (define m (sync/timeout 0.2 in))   ; (cons delta (list byte ...)) or #f
                      (when (and (pair? m) (pair? (cdr m)))
                        (define bs (cdr m))
                        (unless (unbox base)
                          (set-box! base (- (current-inexact-milliseconds) t0)))
                        (set-box! acc (+ (unbox acc) (car m)))
                        (define ms (+ (unbox base) (* 1000.0 (unbox acc))))
                        (define status (car bs))
                        (define note (if (pair? (cdr bs)) (cadr bs) 0))
                        (define vel  (if (and (pair? (cdr bs)) (pair? (cddr bs))) (caddr bs) 0))
                        (set-box! evbox (cons (vector status note vel ms) (unbox evbox))))
                      (loop))))))
      (recorder in thd evbox running))))

;; stop a recorder; returns the captured events in time order.
(define (stop-midi-record! rec)
  (cond
    [(not rec) '()]
    [else
     (set-box! (recorder-running rec) #f)
     (with-handlers ([(lambda (_) #t) void])
       (when rtmidi-close! (rtmidi-close! (recorder-in rec))))
     (sync/timeout 0.5 (recorder-thd rec))
     (reverse (unbox (recorder-events rec)))]))
