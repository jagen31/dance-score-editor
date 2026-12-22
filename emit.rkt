#lang racket/base

;; Gui-free core shared by the DrRacket snips (score-snip.rkt, dance-snip.rkt)
;; and the headless wxme readers (wxme-score.rkt, wxme-dance.rkt).
;;
;; It owns the persisted track model, its Art-4 emission, the facing enum, and
;; readers driven by `read-int` / `read-str` thunks so the same code reconstructs
;; a snip from a GUI editor-stream (get-exact / get-str) or from a wxme stream
;; (read-integer / read-bytes).  No racket/gui here, so the readers load in the
;; render subprocess where the score editor's snip classes are absent.

(require racket/list racket/string racket/vector racket/match shrubbery/parse shrubbery/print "kind.rkt")

(provide (struct-out track) make-track copy-track juggle-arms-index
         FACINGS facing->index index->facing
         DEFAULT-COLS DEFAULT-ROWS QUARTER-PER-COL LETTERS
         row->pitch pitch->row accidental->str q-str indent-lines
         code-art track-body-art viewer-muted? track-shape realizes?
         JUGGLE-ARMS JUGGLE-THROWS juggle-throw-index juggle-throw-label
         track-emit join-art track-max-col tracks->art-string window-tracks
         dance-pose->art make-viewer-track
         tracks->art-lang art-lang->tracks note-art->tracks
         state->score-text state->score-block score-text->state normalize-code
         read-score-data write-score-data read-dance-data)

;; --- facing enum (the index is the persisted format) ---------------------
(define FACINGS (vector 'towards 'right 'away 'left))
(define (facing->index f)
  (or (for/first ([x (in-vector FACINGS)] [i (in-naturals)] #:when (eq? x f)) i) 0))
(define (index->facing i) (vector-ref FACINGS (modulo i 4)))

;; --- juggle enums (the indices are the persisted format) -----------------
;; A juggle figure is (vector arms hand kind): arms one of JUGGLE-ARMS; a throw
;; (hand kind) one of JUGGLE-THROWS, where kind `hold` means no ball thrown
;; (the figure just sets the arms).  Emitted as jongle's `arms` / `throw`.
(define JUGGLE-ARMS (vector 'sides 'left_over_right 'right_over_left))
(define JUGGLE-THROWS
  (vector '(right cross) '(right up) '(right shuttle)
          '(left cross) '(left up) '(left shuttle) '(right hold)))
(define (juggle-throw-index hand kind)
  (define k (if (eq? kind 'hold) '(right hold) (list hand kind)))
  (or (for/first ([x (in-vector JUGGLE-THROWS)] [i (in-naturals)] #:when (equal? x k)) i) 0))
(define (juggle-throw-label hand kind)
  (if (eq? kind 'hold) "hold" (format "~a ~a" (if (eq? hand 'left) "L" "R") kind)))
(define (juggle-arms-index a)
  (or (for/first ([x (in-vector JUGGLE-ARMS)] [i (in-naturals)] #:when (eq? x a)) i) 0))

;; --- track model ---------------------------------------------------------
;; type: the name of its kind (kind.rkt) ; data: a mutable hash, by the kind's shape
;; `top` is the staff's first visible row (0 = the default top; negative once the
;; staff is extended UPWARD).  An #:auto field, so every constructor call is unchanged.
(struct track (type [voice #:mutable] data [oct #:mutable] [rows #:mutable]
                    [top #:mutable #:auto])
  #:auto-value 0)
(define DEFAULT-COLS 16)
(define DEFAULT-ROWS 17)
(define QUARTER-PER-COL 0.25)
(define LETTERS (vector "c" "d" "e" "f" "g" "a" "b"))

(define (make-track type) (track type "" (make-hash) 0 DEFAULT-ROWS))
(define (copy-track t)
  (define h (make-hash))
  (for ([(k v) (in-hash (track-data t))])
    (hash-set! h k (if (vector? v) (vector-copy v) v)))
  (define c (track (track-type t) (track-voice t) h (track-oct t) (track-rows t)))
  (set-track-top! c (track-top t))
  c)

;; the last column a track occupies (for auto-sizing the timeline)
(define (track-max-col t)
  (define d (track-data t))
  (define (most xs) (apply max -1 xs))
  (case (track-shape t)
    [(grid) (if (realizes? t)
                (most (for/list ([v (in-list (hash-ref d 'notes '()))]) (+ (vector-ref v 0) (vector-ref v 2) -1)))
                (most (for/list ([(k v) (in-hash d)]) (+ (car k) (car v) -1))))]
    [(column) (most (hash-keys d))]
    [(span) (most (for/list ([(k v) (in-hash d)]) (+ k (vector-ref v 0) -1)))]
    [else -1]))

;; the shape of a track's kind, or #f for a kind that isn't installed
(define (track-shape t) (let ([k (kind-ref (track-type t))]) (and k (kind-shape k))))
;; whether a track is filled by realizing its code
(define (realizes? t) (let ([k (kind-ref (track-type t))]) (and k (kind-proc k 'realize) #t)))

;; copies of `tracks` holding only the data in columns [lo, hi), shifted so `lo`
;; becomes column 0 -- for playing / looping a selected time range.
(define (window-tracks tracks lo hi) (for/list ([t (in-list tracks)]) (window-track t lo hi)))
(define (window-track t lo hi)
  (define src (track-data t))
  (define h (make-hash))
  (define (keep? c) (and (>= c lo) (< c hi)))
  (define (cp v) (if (vector? v) (vector-copy v) v))
  (case (track-shape t)
    [(grid)
     (cond
       ;; realized code can't be sliced by column, so a sliced viewer plays the
       ;; art of the notes it shows there instead.  A muted one plays nothing.
       [(realizes? t)
        (define cells (make-hash))
        (unless (hash-ref src 'muted #f)
          (for ([v (in-list (hash-ref src 'notes '()))] #:when (keep? (vector-ref v 0)))
            (hash-set! cells (cons (- (vector-ref v 0) lo) (vector-ref v 1)) (cons (vector-ref v 2) (vector-ref v 3)))))
        (hash-set! h 'code (grid-art (kind-ref (track-type t)) cells (track-oct t)))]
       [else
        (for ([(k v) (in-hash src)] #:when (keep? (car k)))
          (hash-set! h (cons (- (car k) lo) (cdr k)) (cp v)))])]
    [(column span)
     (for ([(k v) (in-hash src)] #:when (keep? k)) (hash-set! h (- k lo) (cp v)))]
    [else (for ([(k v) (in-hash src)]) (hash-set! h k (cp v)))])
  (define c (track (track-type t) (track-voice t) h (track-oct t) (track-rows t)))
  (set-track-top! c (track-top t))
  c)

;; --- pitch / formatting helpers ------------------------------------------
;; row + octave shift -> (values pitch-letter octave).  Row 12 is E4.
(define (row->pitch r oct-shift)
  (define d (- 14 r))
  (values (vector-ref LETTERS (modulo d 7))
          (+ 4 oct-shift (inexact->exact (floor (/ d 7))))))
(define (accidental->str a)
  (cond [(= a 1) "#"] [(= a 2) "x"] [(= a -1) "b"] [(= a -2) "bb"] [else ""]))
(define (q-str cols)
  (define x (* cols QUARTER-PER-COL))
  (if (integer? x) (number->string (inexact->exact x)) (number->string x)))
(define (indent-lines s)
  (apply string-append
         (for/list ([l (in-list (string-split s "\n"))]) (string-append "  " l "\n"))))

;; --- per-shape emission ---------------------------------------------------
;; by column, then low to high, so the same notes always print the same way
(define (cell-key<? a b)
  (or (< (car a) (car b)) (and (= (car a) (car b)) (> (cdr a) (cdr b)))))
;; `at [interval a b]: art`, on one line if the art is one line
(define (at-interval a b art)
  (define head (format "at [interval ~a ~a]:" (q-str a) (q-str b)))
  (if (regexp-match? #rx"\n" art)
      (string-append head "\n" (indent-lines art))
      (string-append head " " art "\n")))

;; a grid's items, and its rest wherever nothing is
(define (grid-art k data shift)
  (define item->art (kind-proc k 'item->art))
  (define items
    (for/list ([key (in-list (sort (hash-keys data) cell-key<?))])
      (define v (hash-ref data key))
      (at-interval (car key) (+ (car key) (car v)) (item->art (cdr key) (cdr v) shift))))
  (define rest (kind-proc k 'rest))
  (define covered (make-hash))
  (for ([(key v) (in-hash data)])
    (for ([c (in-range (car key) (+ (car key) (car v)))]) (hash-set! covered c #t)))
  (define end (for/fold ([m 0]) ([(key v) (in-hash data)]) (max m (+ (car key) (car v)))))
  (define rests
    (if (not rest)
        '()
        (let loop ([c 0] [run #f] [acc '()])
          (define (flush acc) (if run (cons (at-interval run c rest) acc) acc))
          (cond
            [(>= c end) (reverse (flush acc))]
            [(hash-ref covered c #f) (loop (add1 c) #f (flush acc))]
            [else (loop (add1 c) (or run c) acc)]))))
  (apply string-append (append items rests)))

;; a column's items, one a beat
(define (column-art k data)
  (define item->art (kind-proc k 'item->art))
  (apply string-append
         (for/list ([col (in-list (sort (hash-keys data) <))])
           (at-interval col (add1 col) (item->art (hash-ref data col))))))

(define (code-art data)
  (apply string-append
         (for/list ([col (in-list (sort (hash-keys data) <))])
           (define v (hash-ref data col))
           (define code (normalize-code (vector-ref v 1)))
           (if (string=? code "") ""
               (string-append (format "at [interval ~a ~a]:\n" (q-str col) (q-str (+ col (vector-ref v 0))))
                              (indent-lines code))))))

(define (track-body-art t)
  (define k (kind-ref (track-type t)))
  (define d (track-data t))
  (case (track-shape t)
    ;; a viewer's art is its code (it stays generative; the staff is a view)
    [(grid) (if (realizes? t) (hash-ref d 'code "") (grid-art k d (track-oct t)))]
    [(column) (column-art k d)]
    [(span) (code-art d)]
    [else (hash-ref d 'art "")]))

;; a muted viewer is drawn for metric reference only -- it contributes nothing to
;; the emitted art or playback.
(define (viewer-muted? t)
  (and (realizes? t) (hash-ref (track-data t) 'muted #f)))

;; a track's emitted art, wrapped in its label (if any).  `playable?` drops the
;; tracks whose kinds don't sound, and those of kinds that aren't installed.
(define (track-emit t playable?)
  (cond
    [(viewer-muted? t) ""]
    [(and playable? (not (let ([k (kind-ref (track-type t))]) (and k (kind-sounds? k))))) ""]
    [else
     (define body (track-body-art t))
     (cond
       [(string=? (string-trim body) "") ""]
       [(string=? (string-trim (track-voice t)) "") body]
       [else (string-append (format "at [~a ~a]:\n" (track-label t) (string-trim (track-voice t)))
                            (indent-lines body))])]))
;; the coordinate a track's label names
(define (track-label t) (let ([k (kind-ref (track-type t))]) (if k (kind-label k) 'voice)))

(define (join-art . parts)
  (string-join (filter (lambda (s) (not (string=? (string-trim s) ""))) parts) "\n"))

;; the whole score's Art-4 (pre + tracks + post), for `read-special` / emission
(define (tracks->art-string tracks pre post)
  (apply join-art (append (list pre) (for/list ([t (in-list tracks)]) (track-emit t #f)) (list post))))

;; --- dance pose emission -------------------------------------------------
(define (dance-pose->art l r facing)
  (format "at [facing ~a]: arm_diagram ~a ~a\n" facing l r))

;; --- build a VIEWER track that holds art verbatim and shows its notes -------
;; A viewer keeps the exact art `code` (so `editor -> art -> editor` round-trips
;; with nothing lost -- registrations, organ maps, `note_to_midi`, references,
;; and all) and displays the realized notes read-only.  `tuples` are the
;; realized notes (vector start end letter-symbol accidental octave) from
;; `note_dumper`, used only for the staff view; an empty list just means the
;; staff isn't populated yet (hit the viewer's refresh) -- the code is intact.
(define (letter->index l)
  (or (for/first ([x (in-vector LETTERS)] [i (in-naturals)] #:when (string=? x l)) i) 0))
(define (make-viewer-track code tuples)
  (define notes
    (for/list ([tp (in-list tuples)])
      (define start (vector-ref tp 0)) (define end (vector-ref tp 1))
      (vector (max 0 (inexact->exact (round (/ start QUARTER-PER-COL))))
              (- 14 (+ (* 7 (- (vector-ref tp 4) 4))
                       (letter->index (symbol->string (vector-ref tp 2)))))
              (max 1 (inexact->exact (round (/ (- end start) QUARTER-PER-COL))))
              (vector-ref tp 3))))
  (define data (make-hash))
  (hash-set! data 'code code)
  (hash-set! data 'notes notes)
  (hash-set! data 'muted #f)
  (define rows (max DEFAULT-ROWS
                    (+ 2 (apply max 0 (map (lambda (v) (vector-ref v 1)) notes)))))
  (track 'viewer "" data 0 rows))

;; --- the score editor's text ----------------------------------------------
;; One text form for the whole editor, under either of two heads:
;;
;;   score ~cols 40:                      // plays as the music it holds
;;     pre:
;;       tempo 100
;;     notes melody ~octave 1 ~rows 25:
;;       at [interval 0 1]: note c 0 4
;;     dance:
;;       at [facing towards]: at [interval 0 1]: arm_diagram 6 6
;;     code melody:
;;       at [interval 0 1]:
;;         motif_1
;;     viewer ~muted:
;;       theme_1
;;
;; `score_editor:` is the "Reflected" editor: the same tracks inside an `ix__:`,
;; with code under `quoted_art:` so it stays uncompiled until `editor_to_music`.
;;
;; Options record what the music does not say, and are left out at their
;; defaults: ~cols (timeline width), ~octave, ~rows and ~top (the staff), ~muted.
;; `score ~text:` is a score to show as text, not as an editor; it plays the same.
;; Code that can't stand as a block (it doesn't parse, or is only a comment) is
;; kept as `unparsed "..."`.  A viewer's drawn notes are not saved; they are
;; realized again from its code.

;; --- printer ---
;; indent every line of `s` by `n` spaces (trimming outer blank lines)
(define (reindent s n)
  (define pad (make-string n #\space))
  (string-join (for/list ([l (in-list (string-split (string-trim s "\n" #:left? #t #:right? #t) "\n"))])
                 (if (string=? (string-trim l) "") "" (string-append pad l)))
               "\n"))
;; `head:` with `body` nested two spaces under it
(define (embedding-text head body) (format "~a:\n~a" head (reindent body 2)))

;; code up to blank lines around it and trailing space, which mean nothing
(define (normalize-code s)
  (define lines (map (lambda (l) (if (string=? (string-trim l) "") "" l)) (string-split s "\n" #:trim? #f)))
  (string-trim (string-join (dropf lines (lambda (l) (string=? l ""))) "\n") #:left? #f))

;; `code` as the body of a block
(define (code-body code)
  (define c (normalize-code code))
  (cond
    [(string=? c "") "."]
    [(equal? c (with-handlers ([exn:fail? (lambda (_) #f)])
                 (block-code (group-block-stx (cadr (syntax->list (parse-all (open-input-string (embedding-text "x" c)))))))))
     c]
    [else (format "unparsed ~a" (string-literal c))]))
(define (string-literal s)
  (string-append
   "\""
   (apply string-append
          (for/list ([c (in-string s)])
            (case c [(#\\) "\\\\"] [(#\") "\\\""] [(#\newline) "\\n"] [(#\tab) "\\t"] [(#\return) "\\r"]
              [else (string c)])))
   "\""))

(define (option name v default) (if (equal? v default) "" (format " ~~~a ~a" name v)))
(define (track-head t)
  (define voice (string-trim (track-voice t)))
  (define d (track-data t))
  (string-append
   (symbol->string (track-type t))
   (if (string=? voice "") "" (string-append " " voice))
   (option "octave" (track-oct t) 0)
   (option "rows" (track-rows t) (default-rows (track-type t) d))
   (option "top" (track-top t) 0)
   (if (viewer-muted? t) " ~muted" "")))
(define (track->text t reflected)
  (define d (track-data t))
  (define (code c) (if reflected (embedding-text "quoted_art" (code-body c)) (code-body c)))
  (define body
    (case (track-shape t)
      [(span)
       (string-join
        (for/list ([col (in-list (sort (hash-keys d) <))])
          (define v (hash-ref d col))
          (embedding-text (format "at [interval ~a ~a]" (q-str col) (q-str (+ col (vector-ref v 0))))
                          (code (vector-ref v 1))))
        "\n")]
      [(grid) (if (realizes? t) (code (hash-ref d 'code "")) (track-body-art t))]
      [else (track-body-art t)]))
  (cond
    ;; a kind that isn't installed is kept as it was written
    [(not (track-shape t)) (hash-ref d 'text)]
    ;; an empty track keeps its header; `.` is the empty placeholder art
    [else (embedding-text (track-head t) (if (string=? (string-trim body) "") "." body))]))

(define (state->score-text tracks cols pre post reflected #:show-as-text? [text? #f])
  (define (verbatim name text)
    (if (string=? (string-trim text) "")
        '()
        (list (embedding-text name (if reflected (embedding-text "quoted_art" (code-body text)) (code-body text))))))
  (define parts (append (verbatim "pre" pre)
                        (for/list ([t (in-list tracks)]) (track->text t reflected))
                        (verbatim "post" post)))
  (define body (if (null? parts) "." (string-join parts "\n")))
  (define opts (string-append (if text? " ~text" "") (option "cols" cols (default-cols tracks))))
  (string-append
   (if reflected
       (embedding-text (string-append "score_editor" opts) (embedding-text "ix__" body))
       (embedding-text (string-append "score" opts) body))
   "\n"))
;; the block as it goes into a program whose line already reads `before`
(define (state->score-block tracks cols pre post reflected before)
  (string-replace (string-trim (state->score-text tracks cols pre post reflected) "\n" #:left? #f)
                  "\n" (string-append "\n" (make-string (string-length before) #\space))))
(define (tracks->art-lang tracks cols pre post) (state->score-text tracks cols pre post #t))

(define (default-rows type data)
  (define k (kind-ref type))
  (if (and k (eq? 'grid (kind-shape k)) (not (kind-proc k 'realize))) (rows-for-notes data) DEFAULT-ROWS))
(define (rows-for-notes d)
  (max DEFAULT-ROWS (+ 2 (apply max 0 (map cdr (hash-keys d))))))
;; from what the text holds, so not a viewer's drawn notes
(define (default-cols tracks)
  (max DEFAULT-COLS
       (+ 2 (apply max 0 (for/list ([t (in-list tracks)] #:unless (realizes? t))
                           (track-max-col t))))))

;; --- reader ---
;; Strict: anything the editor has no place for is an error, never dropped.
(define (cell v)                                         ; inverse of q-str
  (define c (and (real? v) (inexact->exact (* v 4))))
  (unless (and c (integer? c) (>= c 0))
    (error 'score "the editor has no column for beat ~a (it works in quarters of a beat)" v))
  c)
(define (span s e)
  (define n (- (cell e) (cell s)))
  (unless (> n 0) (error 'score "[interval ~a ~a] has no length" s e))
  n)
(define (put! h k v what)
  (when (hash-has-key? h k) (error 'score "two ~a in the same place, at beat ~a" what (q-str (if (pair? k) (car k) k))))
  (hash-set! h k v))
(define (pitch->row letter oct)                          ; inverse of row->pitch (oct-shift 0)
  (- 14 (+ (* 7 (- oct 4)) (letter->index (symbol->string letter)))))
(define (leading-spaces l)
  (let loop ([n 0]) (if (and (< n (string-length l)) (char=? (string-ref l n) #\space)) (loop (add1 n)) n)))
;; a group syntax's trailing block syntax (or #f), that block's child group
;; syntaxes, and the datums of the group's head parts (before the block)
(define (group-block-stx g)
  (define ps (syntax->list g))
  (and ps (let ([lst (last ps)])
            (and (pair? (syntax->datum lst)) (eq? 'block (car (syntax->datum lst))) lst))))
(define (block-groups-stx blk) (if blk (cdr (syntax->list blk)) '()))
(define (group-head g)
  (define ps (cdr (syntax->list g)))
  (map syntax->datum (if (group-block-stx g) (drop-right ps 1) ps)))
(define (group-head-sym g)
  (define d (syntax->datum g))
  (and (pair? d) (eq? 'group (car d)) (pair? (cdr d)) (cadr d)))
(define (unsupported g) (error 'score "the editor can't hold this: ~a" (string-trim (shrubbery-syntax->string g))))

;; the code held by a block: verbatim and dedented, or the string it was kept as
(define (block-code blk)
  (match (map syntax->datum (block-groups-stx blk))
    [(list '(group (op |.|))) ""]
    [(list (list 'group 'unparsed (? string? s))) s]
    [_ (block-text blk)]))
(define (track-code blk reflected)
  (define groups (block-groups-stx blk))
  (cond
    [(not reflected) (block-code blk)]
    [(and (= 1 (length groups)) (eq? 'quoted_art (group-head-sym (car groups))))
     (block-code (group-block-stx (car groups)))]
    [(andmap filler? (map syntax->datum groups)) ""]
    [else (error 'score "`~a` needs its code under `quoted_art:`" (string-trim (shrubbery-syntax->string blk)))]))
(define (block-text blk)
  (cond
    [(not blk) ""]
    [else
     (define lines (string-split (shrubbery-syntax->string blk) "\n" #:trim? #f))
     ;; `:` on its own line, or `: code` on one line
     (define body
       (match lines
         [(cons (regexp #rx"^ *:(.*)$" (list _ rest)) more)
          (if (string=? (string-trim rest) "") more (cons (string-trim rest) more))]
         [_ lines]))
     (define nonblank (filter (lambda (l) (not (string=? (string-trim l) ""))) body))
     (define ind (if (null? nonblank) 0 (apply min (map leading-spaces nonblank))))
     (string-trim
      (string-join (for/list ([l (in-list body)])
                     (if (>= (string-length l) ind) (substring l ind) (string-trim l))) "\n")
      "\n")]))

;; head parts after the name -> (values voice-string option-hash)
(define (head-options parts allowed)
  (define-values (voice opts) (splitf-at parts (lambda (p) (not (option-name p)))))
  (values
   (string-join (map (lambda (p) (format "~a" p)) voice) " ")
   (let loop ([ps opts] [h (hasheq)])
     (cond
       [(null? ps) h]
       [else
        (define name (option-name (car ps)))
        (unless (memq name allowed) (error 'score "unknown option ~~~a" (or name (car ps))))
        (match (cdr ps)
          [rest #:when (memq name '(muted text)) (loop rest (hash-set h name #t))]
          [(list (? exact-integer? n) rest ...) (loop rest (hash-set h name n))]
          [(list '(op -) (? exact-integer? n) rest ...) (loop rest (hash-set h name (- n)))]
          [_ (error 'score "option ~~~a needs a whole number" name)])]))))
(define (option-name p) (and (keyword? p) (string->symbol (keyword->string p))))

(define (filler? d) (member d '((group music_rest) (group (op |.|)))))
(define (embedding->track g reflected)
  (define head (group-head g))
  (define type (car head))
  (define k (kind-ref type))
  (cond
    [k (known->track k g reflected)]
    ;; a kind that isn't installed: kept as written, and its body still plays
    [else
     (define-values (voice _opts)
       (with-handlers ([exn:fail? (lambda (e) (values "" #f))])
         (head-options (cdr head) '(octave rows top muted))))
     (define data (make-hash))
     ;; the lines after the first are indented as in the file; keep them as
     ;; they are under the first
     (define col (or (syntax-column g) 0))
     (hash-set! data 'text
                (string-join (for/list ([l (in-list (string-split (string-trim (shrubbery-syntax->string g)) "\n"))]
                                        [i (in-naturals)])
                               (if (and (> i 0) (>= (leading-spaces l) col)) (substring l col) l))
                             "\n"))
     (hash-set! data 'art (block-text (group-block-stx g)))
     (track type voice data 0 DEFAULT-ROWS)]))

(define (known->track k g reflected)
  (define head (group-head g))
  (define type (car head))
  (define realizing? (and (kind-proc k 'realize) #t))
  (define-values (voice opts) (head-options (cdr head) (if realizing? '(octave rows top muted) '(octave rows top))))
  (define oct (hash-ref opts 'octave 0))
  (define blk (group-block-stx g))
  (define data (make-hash))
  (define (each! f) (for ([c (in-list (block-groups-stx blk))] #:unless (filler? (syntax->datum c))) (f c (syntax->datum c))))
  ;; `at [interval s e]: ...` -> (values s e the datums inside), or #f
  (define (in-interval d)
    (match d
      [(list 'group 'at (list 'brackets (list 'group 'interval s e)) (list-rest 'block ds)) (values s e ds)]
      [_ (values #f #f #f)]))
  (case (kind-shape k)
    [(grid)
     (cond
       [realizing?
        (hash-set! data 'code (track-code blk reflected))
        (hash-set! data 'notes '())
        (hash-set! data 'muted (hash-ref opts 'muted #f))]
       [else
        (define rest (let ([r (kind-proc k 'rest)]) (and r (list (list 'group (string->symbol r))))))
        (each! (lambda (c d)
                 (define-values (s e ds) (in-interval d))
                 (cond
                   [(not s) (unsupported c)]
                   [(equal? ds rest) (void)]          ; worked out again from the items
                   [((kind-proc k 'art->item) ds oct)
                    => (lambda (r+i) (put! data (cons (cell s) (car r+i)) (cons (span s e) (cdr r+i)) (format "`~a` items" type)))]
                   [else (unsupported c)])))])]
    [(column)
     (define old-form (kind-proc k 'old-form))
     (each! (lambda (c d)
              (define-values (s e ds)
                (let-values ([(s e ds) (in-interval d)])
                  (cond
                    [s (values s e ds)]
                    [(and old-form (old-form d)) => (lambda (l) (apply values l))]
                    [else (values #f #f #f)])))
              (define item (and s (= 1 (span s e)) ((kind-proc k 'art->item) ds)))
              (if item (put! data (cell s) item (format "`~a` items" type)) (unsupported c))))]
    [(span)
     (each! (lambda (c d)
              (match d
                [(list 'group 'at (list 'brackets (list 'group 'interval s e)) (list-rest 'block _))
                 (put! data (cell s) (vector (span s e) (track-code (group-block-stx c) reflected)) "pieces of code")]
                [_ (unsupported c)])))])
  (define t (track type voice data oct (hash-ref opts 'rows (default-rows type data))))
  (set-track-top! t (hash-ref opts 'top 0))
  t)

;; -> (values tracks cols pre post reflected)
(define (score-text->state text)
  (define top (syntax->list (parse-all (let ([in (open-input-string text)]) (port-count-lines! in) in))))
  (define g (and top (= 2 (length top)) (cadr top)))
  (define name (and g (group-head-sym g)))
  (unless (and (memq name '(score score_editor)) (group-block-stx g))
    (error 'score "not a `score:` or `score_editor:` block"))
  (define reflected (eq? name 'score_editor))
  (define-values (extra opts) (head-options (cdr (group-head g)) '(cols text)))
  (unless (string=? extra "") (error 'score "unexpected `~a` after `~a`" extra name))
  (define children (block-groups-stx (group-block-stx g)))
  (define parts
    (if (and reflected (= 1 (length children)) (eq? 'ix__ (group-head-sym (car children))))
        (block-groups-stx (group-block-stx (car children)))
        children))
  (define pre #f) (define post #f)
  (define tracks
    (for/fold ([acc '()] #:result (reverse acc)) ([p (in-list parts)] #:unless (filler? (syntax->datum p)))
      (define (code) (track-code (group-block-stx p) reflected))
      (case (group-head-sym p)
        [(pre) (when (or pre (pair? acc)) (error 'score "`pre:` goes first, once")) (set! pre (code)) acc]
        [(post) (when post (error 'score "more than one `post:`")) (set! post (code)) acc]
        [else (when post (error 'score "`post:` goes last")) (cons (embedding->track p reflected) acc)])))
  (values tracks
          (max (hash-ref opts 'cols 0) (if (hash-ref opts 'cols #f) 1 (default-cols tracks)))
          (or pre "") (or post "") reflected))
(define (art-lang->tracks text)
  (define-values (tracks cols pre post reflected) (score-text->state text))
  (values tracks cols pre post))

;; --- reader: REGULAR (inlined) music -> editable notes tracks --------------
;; The lossy `art -> editor` path (menu "Convert selection -> editor"): turn
;; ordinary voiced tonart -- `at [voice V]: at [interval s e]: note L a O` -- into
;; one NOTES track per voice so the staff is EDITABLE (unlike a viewer, which is
;; read-only).  Non-note material (a voice's `manual`, a bare registration, a
;; `dynamic`/`time_sig`) can't live on a staff, so it's kept VERBATIM in `pre`
;; and re-emitted around the tracks -- the organ/routing survives a round-trip.
(define (interval->col v) (inexact->exact (round (* v 4))))
(define (note-datum? d)
  (match d
    [(list 'group 'at (list 'brackets (list 'group 'interval _ _)) (list-rest 'block bs))
     (for/or ([b (in-list bs)]) (match b [(list 'group 'note _ _ _) #t] [_ #f]))]
    [_ #f]))
(define (collect-note! data d)
  (match d
    [(list 'group 'at (list 'brackets (list 'group 'interval s e)) (list-rest 'block bs))
     (define col (interval->col s))
     (define len (max 1 (- (interval->col e) (interval->col s))))
     (for ([b (in-list bs)])
       (match b
         [(list 'group 'note letter acc oct)
          (hash-set! data (cons col (pitch->row letter oct)) (cons len acc))]
         [_ (void)]))]
    [_ (void)]))
;; A selection copied out of a nested `define_art:`/`music:` block carries that
;; block's indentation, and selecting from the first form usually strips the
;; leading spaces off ONLY the first line -- leaving it at column 0 while its
;; siblings sit deeper.  shrubbery is indentation-sensitive, so that ragged shape
;; fails to parse.  Re-pad an under-indented first line up to the sibling column,
;; then dedent every line by the common indent, so the top-level forms align.
(define (dedent-for-parse text)
  (define lines (string-split text "\n" #:trim? #f))
  (define (blank? l) (string=? (string-trim l) ""))
  (define idxs (for/list ([l (in-list lines)] [i (in-naturals)] #:unless (blank? l)) i))
  (cond
    [(null? idxs) text]
    [else
     (define first-i (car idxs))
     (define first-ind (leading-spaces (list-ref lines first-i)))
     (define base (if (null? (cdr idxs)) first-ind
                      (apply min (for/list ([i (in-list (cdr idxs))]) (leading-spaces (list-ref lines i))))))
     (define lines2
       (if (< first-ind base)
           (for/list ([l (in-list lines)] [i (in-naturals)])
             (if (= i first-i) (string-append (make-string (- base first-ind) #\space) l) l))
           lines))
     (string-join
      (for/list ([l (in-list lines2)])
        (cond [(blank? l) ""]
              [(>= (leading-spaces l) base) (substring l base)]
              [else (string-trim l #:right? #f)]))
      "\n")]))

;; A `music:`/`ix__:` wrapper is a semantic form the editor never re-emits, so
;; flattening it into notes would lose it on the way back out.  It's left for the
;; verbatim (viewer) path -- not a voice and not a note, so it falls to `else`.
(define (note-art->tracks text)
  (define top
    (or (with-handlers ([exn:fail? (lambda (_) #f)])
          (syntax->list (parse-all (open-input-string text))))
        (syntax->list (parse-all (open-input-string (dedent-for-parse text))))))
  (define groups (if top (cdr top) '()))
  (define voice-tracks '())            ; reversed
  (define default-data (make-hash))    ; top-level notes with no voice
  (define leftover '())                ; verbatim non-note art, reversed
  (define (add-leftover! s)
    (define t (string-trim s))
    (unless (string=? t "") (set! leftover (cons t leftover))))
  (for ([g (in-list groups)])
    (define d (syntax->datum g))
    (cond
      [(match d
         [(list 'group 'at (list 'brackets (list 'group 'voice v)) (list-rest 'block _)) v]
         [_ #f])
       => (lambda (v)
            (define voice (format "~a" v))
            (define children (block-groups-stx (group-block-stx g)))
            (define data (make-hash))
            (define nonnotes '())
            (for ([c (in-list children)])
              (if (note-datum? (syntax->datum c))
                  (collect-note! data (syntax->datum c))
                  (set! nonnotes (cons c nonnotes))))
            (when (positive? (hash-count data))
              (set! voice-tracks (cons (track 'notes voice data 0 (rows-for-notes data)) voice-tracks)))
            (unless (null? nonnotes)
              (add-leftover!
               (format "at [voice ~a]:\n~a" voice
                       (reindent (string-join (map shrubbery-syntax->string (reverse nonnotes)) "\n") 2)))))]
      [(note-datum? d) (collect-note! default-data d)]
      [else (add-leftover! (shrubbery-syntax->string g))]))
  (define tracks
    (append (reverse voice-tracks)
            (if (positive? (hash-count default-data))
                (list (track 'notes "" default-data 0 (rows-for-notes default-data)))
                '())))
  (define pre (string-join (reverse leftover) "\n"))
  (define maxc (apply max 0 (map track-max-col tracks)))
  (values tracks (max DEFAULT-COLS (+ maxc 2)) pre ""))

;; --- reading (stream-agnostic) -------------------------------------------
;; `read-int` : -> exact-integer ; `read-str` : -> string
(define (read-track read-int read-str ver)
  (define type (string->symbol (read-str)))
  (define voice (read-str))
  (define oct (read-int)) (define rows (read-int))
  (define top (if (and ver (>= ver 10)) (read-int) 0))   ; v10: upward extension
  (define data (make-hash))
  (case type
    [(notes) (for ([_ (in-range (read-int))])
               (define c (read-int)) (define r (read-int))
               (define len (read-int)) (define acc (read-int))
               (hash-set! data (cons c r) (cons (max 1 len) acc)))]
    [(dance) (for ([_ (in-range (read-int))])
               (define col (read-int)) (define l (read-int))
               (define r (read-int)) (define fi (read-int))
               (hash-set! data col (vector l r (index->facing fi))))]
    [(juggle) (for ([_ (in-range (read-int))])
                (define col (read-int)) (define ai (read-int)) (define ti (read-int))
                (define th (vector-ref JUGGLE-THROWS (modulo ti (vector-length JUGGLE-THROWS))))
                (hash-set! data col (vector (vector-ref JUGGLE-ARMS (modulo ai (vector-length JUGGLE-ARMS)))
                                            (car th) (cadr th))))]
    [(code) (for ([_ (in-range (read-int))])
              (define col (read-int)) (define len (read-int)) (define code (read-str))
              (hash-set! data col (vector (max 1 len) code)))]
    [(viewer)
     (hash-set! data 'code (read-str))
     (when (>= ver 8) (hash-set! data 'muted (> (read-int) 0)))
     (hash-set! data 'notes
                (for/list ([_ (in-range (read-int))])
                  (vector (read-int) (read-int) (read-int) (read-int))))])
  (define tr (track type voice data oct rows))
  (set-track-top! tr top)
  tr)

;; migrate an old single-layout snip (v<=6) into tracks.  `ver` is the already-read
;; version (or #f for the very old non-negative-count format).
(define (read-legacy read-int read-str first ver)
  (define notes (make-hash)) (define dancers (make-hash)) (define code-items (make-hash))
  (define oct 0) (define rows DEFAULT-ROWS) (define pre "") (define post "")
  (cond
    [ver
     (when (>= ver 4) (set! oct (read-int)) (set! rows (read-int)))
     (when (>= ver 5) (set! pre (read-str)) (set! post (read-str)))
     (define n (read-int))
     (for ([_ (in-range n)])
       (define c (read-int)) (define r (read-int))
       (define len (read-int)) (define acc (if (>= ver 4) (read-int) 0))
       (hash-set! notes (cons c r) (cons (max 1 len) acc)))
     (define d (read-int))
     (for ([_ (in-range d)])
       (define col (read-int)) (define l (read-int))
       (define r (read-int)) (define fi (read-int))
       (hash-set! dancers col (vector l r (index->facing fi))))
     (when (>= ver 6)
       (define cc (read-int))
       (for ([_ (in-range cc)])
         (define col (read-int)) (define len (read-int)) (define code (read-str))
         (hash-set! code-items col (vector (max 1 len) code))))]
    [else
     (for ([_ (in-range first)])
       (define c (read-int)) (define r (read-int))
       (hash-set! notes (cons c r) (cons 1 0)))
     (with-handlers ([exn:fail? void])
       (define d (read-int))
       (for ([_ (in-range d)])
         (define col (read-int)) (define l (read-int))
         (define r (read-int)) (define fi (read-int))
         (hash-set! dancers col (vector l r (index->facing fi)))))])
  (define ts (list (track 'notes "" notes oct rows)))
  (when (> (hash-count dancers) 0) (set! ts (append ts (list (track 'dance "" dancers 0 DEFAULT-ROWS)))))
  (when (> (hash-count code-items) 0) (set! ts (append ts (list (track 'code "" code-items 0 DEFAULT-ROWS)))))
  (values ts pre post))

;; A score is saved as its text, then the code it holds exactly as typed, which
;; the text tidies (blank lines, indentation) but Check Syntax and errors point
;; into.  Versions before 11 had a layout of their own for each kind of track.
(define SCORE-DATA-VERSION 11)
(define (write-score-data put-int put-str tracks cols pre post reflected)
  (put-int -1) (put-int SCORE-DATA-VERSION)
  (put-str (state->score-text tracks cols pre post reflected))
  (define codes (exact-codes tracks pre post))
  (put-int (length codes))
  (for-each put-str codes))

;; pre, post, then each code in the order of its editor
(define (code-places tracks)
  (append*
   (for/list ([t (in-list tracks)])
     (define d (track-data t))
     (cond
       [(eq? (track-shape t) 'span)
        (for/list ([col (in-list (sort (hash-keys d) <))])
          (define v (hash-ref d col))
          (cons (lambda () (vector-ref v 1)) (lambda (s) (vector-set! v 1 s))))]
       [(realizes? t) (list (cons (lambda () (hash-ref d 'code "")) (lambda (s) (hash-set! d 'code s))))]
       [else '()]))))
(define (exact-codes tracks pre post)
  (list* pre post (map (lambda (p) ((car p))) (code-places tracks))))

;; Read a whole score snip's data.  Returns (values tracks cols pre post reflected),
;; `cols` already grown to hold the content.
(define (read-score-data read-int read-str)
  (define first (read-int))
  (define ver (and (negative? first) (read-int)))
  (define reflected (box #f))
  (define-values (tracks cols pre post)
    (cond
      [(and ver (>= ver 11))
       (define-values (ts cols pre post refl) (score-text->state (read-str)))
       (set-box! reflected refl)
       (define codes (for/list ([_ (in-range (read-int))]) (read-str)))
       (define places (code-places ts))
       (cond
         [(= (length codes) (+ 2 (length places)))
          (for ([p (in-list places)] [c (in-list (cddr codes))]) ((cdr p) c))
          (values ts cols (car codes) (cadr codes))]
         [else (values ts cols pre post)])]
      [(and ver (>= ver 7))
       (define pre (read-str)) (define post (read-str)) (define cols (read-int))
       (when (and ver (>= ver 9)) (set-box! reflected (> (read-int) 0)))
       (define n (read-int))
       (values (for/list ([_ (in-range n)]) (read-track read-int read-str ver)) cols pre post)]
      [else
       (define-values (ts p q) (read-legacy read-int read-str first ver))
       (values ts DEFAULT-COLS p q)]))
  (define maxc (apply max -1 (map track-max-col tracks)))
  (values tracks (max DEFAULT-COLS cols (+ maxc 2)) pre post (unbox reflected)))

;; Read a dance snip's data.  Returns (values l r facing).
(define (read-dance-data read-int read-str)
  (define l (read-int)) (define r (read-int)) (define fi (read-int))
  (values l r (index->facing fi)))
