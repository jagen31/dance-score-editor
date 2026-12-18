#lang racket/base

;; Gui-free core shared by the DrRacket snips (score-snip.rkt, dance-snip.rkt)
;; and the headless wxme readers (wxme-score.rkt, wxme-dance.rkt).
;;
;; It owns the persisted track model, its Art-4 emission, the facing enum, and
;; readers driven by `read-int` / `read-str` thunks so the same code reconstructs
;; a snip from a GUI editor-stream (get-exact / get-str) or from a wxme stream
;; (read-integer / read-bytes).  No racket/gui here, so the readers load in the
;; render subprocess where the score editor's snip classes are absent.

(require racket/list racket/string racket/vector racket/match shrubbery/parse shrubbery/print)

(provide (struct-out track) make-track copy-track juggle-arms-index
         FACINGS facing->index index->facing
         DEFAULT-COLS DEFAULT-ROWS QUARTER-PER-COL LETTERS
         row->pitch pitch->row accidental->str q-str indent-lines
         notes-art dance-art juggle-art code-art track-body-art viewer-muted?
         JUGGLE-ARMS JUGGLE-THROWS juggle-throw-index juggle-throw-label
         track-emit join-art track-max-col tracks->art-string window-tracks
         dance-pose->art make-viewer-track
         tracks->art-lang art-lang->tracks note-art->tracks
         read-score-data read-dance-data)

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
;; type: 'notes | 'dance | 'juggle | 'code | 'viewer ; data: type-specific mutable hash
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
  (define data (track-data t))
  (case (track-type t)
    [(notes) (apply max -1 (for/list ([(k v) (in-hash data)]) (+ (car k) (car v) -1)))]
    [(dance juggle) (apply max -1 (hash-keys data))]
    [(code)  (apply max -1 (for/list ([(k v) (in-hash data)]) (+ k (vector-ref v 0) -1)))]
    [(viewer) (apply max -1 (for/list ([v (in-list (hash-ref data 'notes '()))])
                              (+ (vector-ref v 0) (vector-ref v 2) -1)))]
    [else -1]))

;; copies of `tracks` holding only the data in columns [lo, hi), shifted so `lo`
;; becomes column 0 -- for playing / looping a selected time range.
(define (window-tracks tracks lo hi) (for/list ([t (in-list tracks)]) (window-track t lo hi)))
(define (window-track t lo hi)
  (define src (track-data t))
  (define h (make-hash))
  (define (keep? c) (and (>= c lo) (< c hi)))
  (define (cp v) (if (vector? v) (vector-copy v) v))
  (case (track-type t)
    [(notes)
     (for ([(k v) (in-hash src)] #:when (keep? (car k)))
       (hash-set! h (cons (- (car k) lo) (cdr k)) (cp v)))]
    [(dance juggle code)
     (for ([(k v) (in-hash src)] #:when (keep? k)) (hash-set! h (- k lo) (cp v)))]
    [(viewer)
     ;; a viewer's generative SOURCE can't be sliced by column, so a windowed
     ;; viewer plays its windowed realized notes (the staff view) instead --
     ;; emitted as a notes track below.  A muted viewer contributes nothing.
     (unless (hash-ref src 'muted #f)
       (for ([v (in-list (hash-ref src 'notes '()))] #:when (keep? (vector-ref v 0)))
         (hash-set! h (cons (- (vector-ref v 0) lo) (vector-ref v 1))
                    (cons (vector-ref v 2) (vector-ref v 3)))))]
    [else (for ([(k v) (in-hash src)]) (hash-set! h k (cp v)))])
  (define out-type (if (eq? (track-type t) 'viewer) 'notes (track-type t)))
  (define c (track out-type (track-voice t) h (track-oct t) (track-rows t)))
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

;; --- per-type emission ---------------------------------------------------
(define (notes-art data oct-shift)
  (define note-str
    (apply string-append
           (for/list ([k (in-list (sort (hash-keys data) (lambda (a b) (< (car a) (car b)))))])
             (define-values (letter oct) (row->pitch (cdr k) oct-shift))
             (define len (car (hash-ref data k))) (define acc (cdr (hash-ref data k)))
             (format "at [interval ~a ~a]: note ~a ~a ~a\n"
                     (q-str (car k)) (q-str (+ (car k) len)) letter acc oct))))
  (define covered (make-hash))
  (for ([(k v) (in-hash data)])
    (for ([c (in-range (car k) (+ (car k) (car v)))]) (hash-set! covered c #t)))
  (define end (for/fold ([m 0]) ([(k v) (in-hash data)]) (max m (+ (car k) (car v)))))
  (define rest-str
    (let loop ([c 0] [run #f] [acc ""])
      (define (flush s) (if run (string-append s (format "at [interval ~a ~a]: music_rest\n"
                                                          (q-str run) (q-str c))) s))
      (cond
        [(>= c end) (flush acc)]
        [(hash-ref covered c #f) (loop (add1 c) #f (flush acc))]
        [else (loop (add1 c) (or run c) acc)])))
  (string-append note-str rest-str))

;; RAW arm_diagram poses -- NOT images (a realizer that wants images adds
;; `arm_diagram_to_image` itself; strudel reads the raw poses).
(define (dance-art data)
  (apply string-append
         (for/list ([col (in-list (sort (hash-keys data) <))])
           (define v (hash-ref data col))
           (format "at [facing ~a]: at [interval ~a ~a]: arm_diagram ~a ~a\n"
                   (vector-ref v 2) (q-str col) (q-str (add1 col))
                   (vector-ref v 0) (vector-ref v 1)))))

;; jongle figures: each column's `arms` (always -- explicit beats out implied)
;; and its `throw` (unless it's a hold)
(define (juggle-art data)
  (apply string-append
         (for/list ([col (in-list (sort (hash-keys data) <))])
           (define v (hash-ref data col))
           (string-append
            (format "at [interval ~a ~a]:\n  arms ~a\n" (q-str col) (q-str (add1 col)) (vector-ref v 0))
            (if (eq? (vector-ref v 2) 'hold) ""
                (format "  throw ~a ~a\n" (vector-ref v 1) (vector-ref v 2)))))))

(define (code-art data)
  (apply string-append
         (for/list ([col (in-list (sort (hash-keys data) <))])
           (define v (hash-ref data col))
           (define code (string-trim (vector-ref v 1)))
           (if (string=? code "") ""
               (string-append (format "at [interval ~a ~a]:\n" (q-str col) (q-str (+ col (vector-ref v 0))))
                              (indent-lines code))))))

(define (track-body-art t)
  (case (track-type t)
    [(notes) (notes-art (track-data t) (track-oct t))]
    [(dance) (dance-art (track-data t))]
    [(juggle) (juggle-art (track-data t))]
    [(code)  (code-art (track-data t))]
    ;; a viewer emits its SOURCE code (it stays generative; the staff is a view)
    [(viewer) (hash-ref (track-data t) 'code "")]))

;; a muted viewer is drawn for metric reference only -- it contributes nothing to
;; the emitted art or playback.
(define (viewer-muted? t)
  (and (eq? (track-type t) 'viewer) (hash-ref (track-data t) 'muted #f)))

;; a track's emitted art, wrapped in its voice (if any).  `playable?` drops dance
;; and juggle tracks (arm_diagram / arms / throw aren't bound in the audio module).
(define (track-emit t playable?)
  (cond
    [(viewer-muted? t) ""]
    [(and playable? (memq (track-type t) '(dance juggle))) ""]
    [else
     (define body (track-body-art t))
     (cond
       [(string=? (string-trim body) "") ""]
       [(string=? (string-trim (track-voice t)) "") body]
       [else (string-append (format "at [voice ~a]:\n" (string-trim (track-voice t)))
                            (indent-lines body))])]))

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

;; --- the score editor's art language --------------------------------------
;; A self-contained `score_editor` embedding wrapping an `ix__` (tonart's
;; indexing sequence form) of one EMBEDDING per track.  `notes` and `dance`
;; carry inert positioned art directly (unquoted); `code`, `viewer`, `pre` and
;; `post` carry their art inside a `quoted_art:` block.  `quoted_art` is an
;; object, so the art code inside it stays UNCOMPILED (generative forms,
;; motifs, rewriters don't run) until `unwrap_editor` evaluates it at the
;; block's coordinates (see score_editor.rhm's `unwrap_editor` in this package).
;;
;;   score_editor:
;;     ix__:
;;       pre:
;;         quoted_art:
;;           dynamic mf                       // omitted when empty
;;       notes melody:                        // `TYPE [voice]:` per track
;;         at [interval 0 1]: note c 0 4
;;         at [interval 1 2]: note d 1 4
;;       dance:
;;         at [facing towards]: at [interval 0 1]: arm_diagram 6 6
;;       code melody:
;;         at [interval 0 1]:
;;           quoted_art:
;;             motif_1
;;       viewer organ:
;;         quoted_art:
;;           organ_map
;;
;; It round-trips through the real shrubbery parser: notes / poses come off the
;; datum, and each `quoted_art:` block comes back verbatim via
;; `shrubbery-syntax->string`.

;; --- printer: tracks -> art-language text ---
;; indent every line of `s` by `n` spaces (trimming outer blank lines)
(define (reindent s n)
  (define pad (make-string n #\space))
  (string-join (for/list ([l (in-list (string-split (string-trim s "\n" #:left? #t #:right? #t) "\n"))])
                 (if (string=? (string-trim l) "") "" (string-append pad l)))
               "\n"))
;; `head:` with `body` nested two spaces under it
(define (embedding-text head body) (format "~a:\n~a" head (reindent body 2)))
;; a `quoted_art:` block holding art code verbatim
(define (quoted-art-block code) (embedding-text "quoted_art" code))
(define (track-embedding-body t)
  (define d (track-data t))
  (case (track-type t)
    [(notes) (notes-art d (track-oct t))]
    [(dance) (dance-art d)]
    [(juggle) (juggle-art d)]
    [(code)
     (string-join
      (for/list ([col (in-list (sort (hash-keys d) <))])
        (define v (hash-ref d col))
        (embedding-text (format "at [interval ~a ~a]" (q-str col) (q-str (+ col (vector-ref v 0))))
                        (quoted-art-block (vector-ref v 1))))
      "\n")]
    [(viewer) (quoted-art-block (hash-ref d 'code ""))]))
(define (track->embedding t)
  (define voice (string-trim (track-voice t)))
  (define type (symbol->string (track-type t)))
  (define head (if (string=? voice "") type (string-append type " " voice)))
  ;; an empty track still needs its header (and a non-empty block) so its type
  ;; and voice round-trip; a bare `music_rest` is inert once unwrapped
  (define body (string-trim (track-embedding-body t)))
  (embedding-text head (if (string=? body "") "music_rest" body)))
(define (verbatim-embedding name text)
  (and (not (string=? (string-trim text) ""))
       (embedding-text (symbol->string name) (quoted-art-block text))))
(define (tracks->art-lang tracks cols pre post)
  (define parts (filter values (append (list (verbatim-embedding 'pre pre))
                                        (map track->embedding tracks)
                                        (list (verbatim-embedding 'post post)))))
  (string-append (embedding-text "score_editor" (embedding-text "ix__" (string-join parts "\n"))) "\n"))

;; --- reader: art-language text -> (values tracks cols pre post) ---
(define (i x) (inexact->exact (round x)))
(define (interval->col v) (i (* v 4)))                 ; inverse of q-str
(define (pitch->row letter oct)                        ; inverse of row->pitch (oct-shift 0)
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
;; the art text of the first `quoted_art:` block among `groups`, dedented
(define (quoted-art-code groups)
  (or (for/or ([g (in-list groups)])
        (and (eq? 'quoted_art (group-head-sym g)) (block-text (group-block-stx g))))
      ""))
(define (block-text blk)
  (cond
    [(not blk) ""]
    [else
     (define lines (string-split (shrubbery-syntax->string blk) "\n" #:trim? #f))
     (define body (if (and (pair? lines) (string=? (string-trim (car lines)) ":")) (cdr lines) lines))
     (define nonblank (filter (lambda (l) (not (string=? (string-trim l) ""))) body))
     (define ind (if (null? nonblank) 0 (apply min (map leading-spaces nonblank))))
     (string-trim
      (string-join (for/list ([l (in-list body)])
                     (if (>= (string-length l) ind) (substring l ind) (string-trim l))) "\n")
      "\n")]))
(define (embedding->track g head)
  (define voice (if (>= (length head) 2) (format "~a" (cadr head)) ""))
  (define groups (block-groups-stx (group-block-stx g)))
  (case (car head)
    [(notes)
     (define data (make-hash))
     (for ([n (in-list groups)])
       (match (syntax->datum n)
         [(list 'group 'at (list 'brackets (list 'group 'interval s e))
                (list 'block (list 'group 'note letter acc oct)))
          (hash-set! data (cons (interval->col s) (pitch->row letter oct))
                     (cons (- (interval->col e) (interval->col s)) acc))]
         [_ (void)]))                    ; music_rest fillers carry no grid data
     (track 'notes voice data 0 (rows-for-notes data))]
    [(dance)
     (define data (make-hash))
     (for ([p (in-list groups)])
       (match (syntax->datum p)
         [(list 'group 'at (list 'brackets (list 'group 'facing facing))
                (list 'block (list 'group 'at (list 'brackets (list 'group 'interval s _))
                                   (list 'block (list 'group 'arm_diagram l r)))))
          (hash-set! data (interval->col s) (vector l r facing))]
         [_ (void)]))
     (track 'dance voice data 0 DEFAULT-ROWS)]
    [(juggle)
     (define data (make-hash))
     (for ([p (in-list groups)])
       (match (syntax->datum p)
         [(list 'group 'at (list 'brackets (list 'group 'interval s _)) (list-rest 'block items))
          (define arms (or (for/or ([it (in-list items)]) (match it [(list 'group 'arms a) a] [_ #f])) 'sides))
          (define th (for/or ([it (in-list items)]) (match it [(list 'group 'throw h k) (list h k)] [_ #f])))
          (hash-set! data (interval->col s)
                     (vector arms (if th (car th) 'right) (if th (cadr th) 'hold)))]
         [_ (void)]))
     (track 'juggle voice data 0 DEFAULT-ROWS)]
    [(code)
     (define data (make-hash))
     (for ([c (in-list groups)])
       (match (syntax->datum c)
         [(list 'group 'at (list 'brackets (list 'group 'interval s e)) (list-rest 'block _))
          (hash-set! data (interval->col s)
                     (vector (- (interval->col e) (interval->col s))
                             (quoted-art-code (block-groups-stx (group-block-stx c)))))]
         [_ (void)]))
     (track 'code voice data 0 DEFAULT-ROWS)]
    [(viewer)
     (define data (make-hash))
     (hash-set! data 'code (quoted-art-code groups))
     (hash-set! data 'notes '())
     (hash-set! data 'muted #f)
     (track 'viewer voice data 0 DEFAULT-ROWS)]))
(define (rows-for-notes d)
  (max DEFAULT-ROWS (+ 2 (apply max 0 (map cdr (hash-keys d))))))
(define (art-lang->tracks text)
  (define top (syntax->list (parse-all (open-input-string text))))
  (define se (and top (= 2 (length top)) (cadr top)))
  (unless (and se (eq? 'score_editor (group-head-sym se)))
    (error 'art-lang->tracks "not a `score_editor:` art-language program"))
  (define se-children (block-groups-stx (group-block-stx se)))
  (define ix (for/or ([g (in-list se-children)]) (and (eq? 'ix__ (group-head-sym g)) g)))
  (define embeddings (if ix (block-groups-stx (group-block-stx ix)) se-children))
  (define pre "") (define post "") (define tracks '())
  (for ([g (in-list embeddings)])
    (define head (group-head g))
    (case (car head)
      [(pre) (set! pre (quoted-art-code (block-groups-stx (group-block-stx g))))]
      [(post) (set! post (quoted-art-code (block-groups-stx (group-block-stx g))))]
      [else (set! tracks (cons (embedding->track g head) tracks))]))
  (set! tracks (reverse tracks))
  (define maxc (apply max 0 (map track-max-col tracks)))
  (values tracks (max DEFAULT-COLS (+ maxc 2)) pre post))

;; --- reader: REGULAR (inlined) music -> editable notes tracks --------------
;; The lossy `art -> editor` path (menu "Convert selection -> editor"): turn
;; ordinary voiced tonart -- `at [voice V]: at [interval s e]: note L a O` -- into
;; one NOTES track per voice so the staff is EDITABLE (unlike a viewer, which is
;; read-only).  Non-note material (a voice's `manual`, a bare registration, a
;; `dynamic`/`time_sig`) can't live on a staff, so it's kept VERBATIM in `pre`
;; and re-emitted around the tracks -- the organ/routing survives a round-trip.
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

;; Read a whole score snip's data.  Returns (values tracks cols pre post),
;; `cols` already grown to hold the content.  Mirrors score-snip-class%'s `read`.
(define (read-score-data read-int read-str)
  (define first (read-int))
  (define ver (and (negative? first) (read-int)))
  (define reflected (box #f))
  (define-values (tracks cols pre post)
    (cond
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
