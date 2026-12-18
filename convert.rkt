#lang racket/base

;; Convert a program between the two ways of saving score editors: DrRacket's
;; WXME format, where they are embedded editors, and plain text, where they are
;; `score:` blocks (see emit.rkt).
;;
;;   racket -l score_dance_editor/convert song.rhm            writes song-text.rhm
;;   racket -l score_dance_editor/convert song-text.rhm out.rhm
;;
;; The direction is taken from the input.  The input is never changed, an
;; existing file is never overwritten, and nothing is written unless reading the
;; result back gives the same program and the same scores.

(require racket/class racket/gui/base racket/list racket/match racket/string racket/file racket/path racket/cmdline
         framework shrubbery/parse (only-in shrubbery/lex lex-all token-name token-e)
         "emit.rkt" (only-in "score-snip.rkt" score-snip%))
(provide convert-file wxme-file? read-wxme read-text parts->text write-wxme difference
         text->parts read-score join-strings score-text? import-insertion snip->score score->snip (struct-out score))

(define (fail fmt . args) (raise-user-error 'convert (apply format fmt args)))

;; A program is a list of parts: strings, and `score`s where the editors sit.
(struct score (tracks cols pre post reflected) #:transparent)

(define (wxme-file? path)
  (regexp-match? #rx#"^(#reader[(]lib\"read.ss\"\"wxme\"[)])?WXME"
                 (call-with-input-file path (lambda (in) (let ([b (read-bytes 60 in)]) (if (eof-object? b) #"" b))))))

(define (join-strings parts)
  (let loop ([ps parts] [acc '()])
    (cond [(null? ps) (reverse acc)]
          [(and (string? (car ps)) (string=? (car ps) "")) (loop (cdr ps) acc)]
          [(and (string? (car ps)) (pair? acc) (string? (car acc)))
           (loop (cdr ps) (cons (string-append (car acc) (car ps)) (cdr acc)))]
          [else (loop (cdr ps) (cons (car ps) acc))])))

;; --- WXME ---
(define (read-wxme path)
  (define t (new text%))
  (with-handlers ([exn:fail? (lambda (e) (fail "could not load ~a; it may hold an editor other than a score" path))])
    (send t load-file path 'guess #f))
  (join-strings
   (let loop ([s (send t find-first-snip)])
     (cond
       [(not s) '()]
       [(is-a? s score-snip%)
        (cons (snip->score s) (loop (send s next)))]
       [(is-a? s string-snip%) (cons (send s get-text 0 (send s get-count)) (loop (send s next)))]
       [else (fail "~a holds a ~a, which has no text form yet" path
                   (let ([c (send s get-snipclass)]) (if c (send c get-classname) "unknown editor")))]))))
(define (snip->score s)
  (score (get-field tracks s) (get-field cols s) (get-field pre s) (get-field post s) (get-field reflected s)))
(define (score->snip p)
  (new score-snip% [tracks (map copy-track (score-tracks p))] [cols (score-cols p)]
       [pre (score-pre p)] [post (score-post p)] [reflected (score-reflected p)]))

(define (write-wxme parts path)
  (define t (new text%))
  (send t set-style-list (editor:get-standard-style-list))
  (for ([p (in-list parts)])
    (send t insert
          (if (string? p) p (score->snip p))
          (send t last-position)))
  (unless (send t save-file path 'standard #f) (fail "could not save ~a" path)))

;; --- text ---
(define (parts->text parts)
  (define out (open-output-string))
  (for/fold ([line ""]) ([p (in-list parts)])
    (define s
      (if (string? p)
          p
          (string-replace
           (string-trim (state->score-text (score-tracks p) (score-cols p) (score-pre p) (score-post p) (score-reflected p))
                        "\n" #:left? #f)
           "\n" (string-append "\n" (make-string (string-length line) #\space)))))
    (write-string s out)
    (last (string-split (string-append line s) "\n" #:trim? #f)))
  (get-output-string out))

(define (parse str) (parse-all (let ([in (open-input-string str)]) (port-count-lines! in) in)))

;; a `#lang` line isn't shrubbery; blank it out so positions stay put
(define (blank-lang str)
  (regexp-replace #rx"^#lang[^\n]*" str (lambda (m) (make-string (string-length m) #\space))))

;; could `str` hold a score?
(define (score-text? str) (regexp-match? HEAD str))
(define HEAD #px"(?m:(?<![^\\s:])score(?:_editor)?(?:[ \t][^:\n\"]*)?:[ \t]*$)")

;; the `score:` / `score_editor:` blocks, as (list start end column), in order
(define (score-blocks str)
  (define stx (with-handlers ([exn:fail? (lambda (e) #f)]) (parse (blank-lang str))))
  (if stx
      (parsed-blocks str stx)
      ;; the program is unfinished, so go by how the lines look
      (let loop ([i 0])
        (define m (regexp-match-positions HEAD str i #f #f (string->bytes/utf-8 (substring str 0 i))))
        (cond
          [(not m) '()]
          [else
           (define start (caar m))
           (define line-start (let back ([j start]) (if (or (= j 0) (char=? #\newline (string-ref str (sub1 j)))) j (back (sub1 j)))))
           (cond
             [(regexp-match? #rx"//" (substring str line-start start)) (loop (cdar m))]
             [else
              (define b (list start (block-end str start (- start line-start)) (- start line-start)))
              (cons b (loop (max (cadr b) (cdar m))))])]))))
(define (parsed-blocks str stx)
  (define found '())
  (let walk ([stx stx])
    (define l (syntax->list stx))
    (when l
      (define d (map (lambda (x) (and (identifier? x) (syntax-e x))) l))
      (define end (last-token-end stx))
      (if (and (pair? (cdr d)) (eq? 'group (car d)) (memq (cadr d) '(score score_editor))
               (let ([b (syntax->list (last l))]) (and b (pair? b) (eq? 'block (syntax-e (car b))))))
          (set! found (cons (list (sub1 (syntax-position (cadr l))) end (syntax-column (cadr l))) found))
          (for-each walk l))))
  (for/list ([b (in-list (reverse found))])
    (define start (car b)) (define col (caddr b))
    (define end (block-end str start col))
    (when (< end (cadr b)) (fail "can't tell where the score on line ~a ends" (line-number str start)))
    (list start end col)))
;; a trailing comment is not in the syntax, so take every line that is indented
;; under the head, up to the last one with something on it
(define (block-end str start col)
  (let loop ([i (line-end str start)] [end (line-end str start)])
    (cond
      [(>= i (string-length str)) end]
      [else
       (define e (line-end str (add1 i)))
       (define l (substring str (add1 i) e))
       (cond [(string=? (string-trim l) "") (loop e end)]
             [(> (- (string-length l) (string-length (string-trim l #:right? #f))) col) (loop e e)]
             [else end])])))
(define (line-end str i) (let loop ([i i]) (if (or (>= i (string-length str)) (char=? (string-ref str i) #\newline)) i (loop (add1 i)))))
(define (line-number str i) (add1 (for/sum ([c (in-string str 0 i)]) (if (char=? c #\newline) 1 0))))
(define (last-token-end stx)
  (let loop ([s stx] [m 0])
    (define l (syntax->list s))
    (define here (if (and (syntax-position s) (syntax-span s)) (+ -1 (syntax-position s) (syntax-span s)) 0))
    (for/fold ([m (max m here)]) ([x (in-list (or l '()))]) (loop x m))))

(define (read-text str) (text->parts str #f))
;; A `score ~text:` stays text.  `keep-bad?` leaves a score that can't be read
;; as the text it is.
(define (text->parts str keep-bad?)
  (join-strings
   (let loop ([i 0] [blocks (score-blocks str)])
     (cond
       [(null? blocks) (list (substring str i))]
       [else
        (define-values (start end col) (apply values (car blocks)))
        (define s
          (with-handlers ([exn:fail?
                           (lambda (e)
                             (if keep-bad?
                                 (substring str start end)
                                 (fail "the score on line ~a: ~a" (line-number str start) (exn-message e))))])
            (define src (regexp-replace* (regexp (format "\n {0,~a}" col)) (substring str start end) "\n"))
            (if (regexp-match? #px"^score(_editor)?[^:\n\"]*~text\\b" src) (substring str start end) (read-score src))))
        (list* (substring str i start) s (loop end (cdr blocks)))]))))
(define (read-score src)
  (define-values (tracks cols pre post reflected) (score-text->state src))
  (define s (score tracks cols pre post reflected))
  ;; the editor has nowhere to keep a comment that isn't in its code
  (define lost (remove* (comments (parts->text (list s))) (comments src)))
  (unless (null? lost) (error 'score "it has a comment the editor can't hold: ~a" (car lost)))
  s)
(define (comments str)
  (for/list ([t (in-list (lex-all (open-input-string str) (lambda (tok msg) (fail "~a" msg))))]
             #:when (eq? 'comment (token-name t)))
    (string-trim (format "~a" (token-e t)))))

;; --- the import a text file needs ---
(define IMPORT "score_dance_editor/score open")
(define (add-import parts)
  (define head (if (and (pair? parts) (string? (car parts))) (car parts) ""))
  (match (import-insertion head)
    [#f parts]
    [(cons at str) (cons (string-append (substring head 0 at) str (substring head at)) (cdr parts))]
    ['nowhere (fail "found nowhere to import `~a`" IMPORT)]))
;; what to add to the text before the first score: (cons position string), or
;; #f if it already has the import
(define (import-insertion head)
  (cond
    [(regexp-match? #px"score_dance_editor/score(_editor)?(\\.rhm)?[\")]* +open" head) #f]
    ;; a new first line in the `import:` block
    [(regexp-match-positions #px"(?m:^import:[ \t]*\n+([ \t]+))" head)
     => (lambda (m) (cons (car (cadr m)) (string-append (substring head (car (cadr m)) (cdr (cadr m))) IMPORT "\n")))]
    ;; the first import is on the `import:` line itself
    [(regexp-match-positions #px"(?m:^import:[ \t]+)(?=[^ \t\n])" head)
     => (lambda (m) (cons (cdar m) (string-append IMPORT "\n" (make-string (- (cdar m) (caar m)) #\space))))]
    [(regexp-match-positions #px"^#lang rhombus[^\n]*\n" head)
     => (lambda (m) (cons (cdar m) (string-append "\nimport:\n  " IMPORT "\n")))]
    [else 'nowhere]))

;; --- checking ---
;; #f, or the first thing that differs between two programs
(define (difference as bs)
  (cond
    [(not (= (length as) (length bs)))
     (format "~a pieces became ~a" (length as) (length bs))]
    [else
     (for/or ([a (in-list as)] [b (in-list bs)] [n (in-naturals)])
       (cond
         [(and (string? a) (string? b)) (and (not (string=? a b)) "the code around the scores changed")]
         [(or (string? a) (string? b)) "a score moved"]
         [else (let ([d (score-difference a b)]) (and d (format "score ~a: ~a" (add1 (count score? (take as n))) d)))]))]))
(define (score-difference a b)
  (define (differs what x y) (and (not (equal? x y)) (format "~a: ~s became ~s" what x y)))
  (or (differs "Reflected" (score-reflected a) (score-reflected b))
      (differs "width" (score-cols a) (score-cols b))
      (differs "pre" (normalize-code (score-pre a)) (normalize-code (score-pre b)))
      (differs "post" (normalize-code (score-post a)) (normalize-code (score-post b)))
      (differs "tracks" (length (score-tracks a)) (length (score-tracks b)))
      (for/or ([x (in-list (score-tracks a))] [y (in-list (score-tracks b))])
        (or (differs "track type" (track-type x) (track-type y))
            (differs "voice" (string-trim (track-voice x)) (string-trim (track-voice y)))
            (differs "octave" (track-oct x) (track-oct y))
            (differs "rows" (track-rows x) (track-rows y))
            (differs "top" (track-top x) (track-top y))
            (differs (format "~a" (track-type x)) (track-content x) (track-content y))))))
;; everything a track holds, less what is remade from it (a viewer's notes)
(define (track-content t)
  (define d (track-data t))
  (case (track-type t)
    [(viewer) (list (normalize-code (hash-ref d 'code "")) (and (hash-ref d 'muted #f) #t))]
    [(code) (for/hash ([(k v) (in-hash d)]) (values k (cons (vector-ref v 0) (normalize-code (vector-ref v 1)))))]
    [(juggle) (for/hash ([(k v) (in-hash d)])
                ;; a hold throws nothing, so its hand means nothing
                (values k (if (eq? 'hold (vector-ref v 2)) (vector-ref v 0) (vector->list v))))]
    [(dance) (for/hash ([(k v) (in-hash d)]) (values k (vector->list v)))]
    [else (for/hash ([(k v) (in-hash d)]) (values k v))]))

;; --- converting ---
(define (convert-file in [out (default-output in)])
  (when (file-exists? out) (fail "~a already exists" out))
  (define-values (base name dir?) (split-path (path->complete-path out)))
  (define to-text? (wxme-file? in))
  (define parts
    (if to-text? (add-import (read-wxme in)) (read-text (file->string in))))
  (when (andmap string? parts) (fail "~a has no score editors in it" in))
  (define tmp (make-temporary-file "score-convert~a.rhm" #f base))
  (dynamic-wind
   void
   (lambda ()
     (if to-text?
         (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-string (parts->text parts) o)))
         (write-wxme parts tmp))
     (define d (difference parts (if to-text? (read-text (file->string tmp)) (read-wxme tmp))))
     (when d (fail "~a would not survive, so nothing was written: ~a" in d))
     (rename-file-or-directory tmp out #f))
   (lambda () (when (file-exists? tmp) (delete-file tmp))))
  (values out (count score? parts)))

(define (default-output in)
  (define s (regexp-replace #rx"[.]rhm$" (if (path? in) (path->string in) in) ""))
  (string-append (if (wxme-file? in) (string-append s "-text") (string-append (regexp-replace #rx"-text$" s "") "-wxme")) ".rhm"))

(module+ main
  (command-line
   #:program "convert"
   #:args (in [out #f])
   (define-values (written n) (if out (convert-file in out) (convert-file in)))
   (printf "~a: ~a score~a\n" written n (if (= n 1) "" "s"))))
