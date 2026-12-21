#lang racket/base

;; Where the code in a score came from.  A score becomes a program as one piece
;; of text; `read-art` parses that text and gives whatever was typed in a hole
;; its place in that hole, so errors and Check Syntax can point at it.

(require racket/list racket/string shrubbery/parse "emit.rkt")
(provide read-art tracks-codes encode-position decode-position)

;; the codes of `tracks` in the order their holes appear:
;; (list (cons track column-or-#f) string)
(define (tracks-codes tracks)
  (append*
   (for/list ([t (in-list tracks)])
     (case (track-type t)
       [(code) (for/list ([col (in-list (sort (hash-keys (track-data t)) <))])
                 (list (cons t col) (vector-ref (hash-ref (track-data t) col) 1)))]
       [(viewer) (list (list (cons t #f) (hash-ref (track-data t) 'code "")))]
       [else '()]))))

;; emit : (listof track) -> string
;; place : hole-index offset -> (values source line column position), for the
;;   character at `offset` of a hole; position #f if it has none
;; -> syntax; everything not from a hole has no place, as it isn't in any text
(define (read-art emit tracks place)
  (define art (emit tracks))
  (define stx
    (with-handlers ([exn:fail:read? (lambda (e) (blame-hole tracks place) (raise e))])
      (parse-all (let ([in (open-input-string art)]) (port-count-lines! in) in))))
  (define segments (with-handlers ([exn:fail? (lambda (e) '())]) (find-segments art emit tracks)))
  ;; the hole offset for a position in the art: (cons index offset) or #f
  (define (from-hole pos)
    (for/or ([s (in-list segments)])
      (and (<= (segment-start s) pos) (<= pos (segment-end s))
           (cons (segment-hole s) (+ (segment-offset s) (- pos (segment-start s)))))))
  (define (place-of s)
    (define p (and (syntax-position s) (syntax-span s) (sub1 (syntax-position s))))
    (define a (and p (from-hole p)))
    (define b (and a (from-hole (+ p (syntax-span s)))))
    (cond
      [(and b (= (car a) (car b)) (<= (cdr a) (cdr b)))
       (define-values (src line col pos) (place (car a) (cdr a)))
       (and pos (vector src line col pos (- (cdr b) (cdr a))))]
      [else #f]))
  (let loop ([s stx])
    (cond
      [(syntax? s)
       (define where (place-of s))
       (define d (loop (syntax-e s)))
       (if where (datum->syntax #f d where s) (datum->syntax #f d))]
      [(pair? s) (cons (loop (car s)) (loop (cdr s)))]
      [else s])))

;; raise the error in the first code that can't be read on its own, where it is
(define (blame-hole tracks place)
  (for ([c (in-list (tracks-codes tracks))] [i (in-naturals)])
    (define in (open-input-string (cadr c)))
    (port-count-lines! in)
    (with-handlers ([exn:fail:read?
                     (lambda (e)
                       (define locs
                         (for/list ([l (in-list (exn:fail:read-srclocs e))] #:when (srcloc-position l))
                           (define-values (src line col pos) (place i (sub1 (srcloc-position l))))
                           (if pos (srcloc src line col pos (or (srcloc-span l) 1)) l)))
                       (raise (exn:fail:read (regexp-replace #rx"^[^ ]*: " (exn-message e) "")
                                             (exn-continuation-marks e) locs)))])
      (parse-all in))))

;; the art from `start` to `end` is a line of `hole`, from `offset` in it
(struct segment (start end hole offset))

;; Emit the tracks again with a name where each code was, and line that up with
;; the art: the lines that differ are the code's.
(define (find-segments art emit tracks)
  (define codes (map cadr (tracks-codes tracks)))
  (define names (for/list ([i (in-naturals)] [c (in-list codes)]) (format "score_hole_~a" i)))
  (define marked (emit (with-codes tracks names)))
  (define (lines s) (filter (lambda (l) (non-blank? (cdr l))) (string-lines s)))
  (let loop ([as (lines art)] [ms (lines marked)] [acc '()])
    (cond
      [(null? ms) (if (null? as) acc '())]
      [(index-of names (string-trim (cdar ms)))
       => (lambda (hole)
            (define code (lines (list-ref codes hole)))
            (define n (length code))
            (cond
              [(and (<= n (length as))
                    (for/and ([a (in-list as)] [c (in-list code)]) (string=? (string-trim (cdr a)) (string-trim (cdr c)))))
               (loop (drop as n) (cdr ms)
                     (append (for/list ([a (in-list as)] [c (in-list code)])
                               (define start (+ (car a) (indent-of (cdr a))))
                               (segment start (+ start (string-length (string-trim (cdr a))))
                                        hole (+ (car c) (indent-of (cdr c)))))
                             acc))]
              ;; an empty or unfinished code is emitted as something else
              [(and (pair? as) (<= n 1)) (loop (if (= n 0) as (cdr as)) (cdr ms) acc)]
              [else (loop (if (null? as) as (cdr as)) (cdr ms) acc)]))]
      [(and (pair? as) (string=? (cdar as) (cdar ms))) (loop (cdr as) (cdr ms) acc)]
      [else '()])))

(define (non-blank? l) (not (string=? (string-trim l) "")))
(define (indent-of l) (- (string-length l) (string-length (string-trim l #:right? #f))))
;; (listof (cons start line))
(define (string-lines s)
  (for/fold ([at 0] [acc '()] #:result (reverse acc)) ([l (in-list (regexp-split #rx"\n" s))])
    (values (+ at (string-length l) 1) (cons (cons at l) acc))))

(define (with-codes tracks names)
  (define copies (map copy-track tracks))
  (for ([c (in-list (tracks-codes copies))] [name (in-list names)])
    (define t (caar c)) (define col (cdar c))
    (cond
      [(string=? (string-trim (cadr c)) "") (void)]        ; nothing is emitted for it
      [col (vector-set! (hash-ref (track-data t) col) 1 name)]
      [else (hash-set! (track-data t) 'code name)]))
  copies)

;; --- one number for a place in a hole --------------------------------------
;; DrRacket's background check reads the saved form of a program in another
;; process and reports each place as one position in the program.  A place in a
;; hole is a position no program is long enough to have, so it can be told apart
;; and taken to its hole (see text-files.rkt).
(define PER-HOLE 1000000)
(define PER-SNIP (* 1000 PER-HOLE))
;; snip-pos : the score's position in the program, from 0
(define (encode-position snip-pos hole offset)
  (+ (* (add1 snip-pos) PER-SNIP) (* hole PER-HOLE) offset))
;; -> (values snip-pos hole offset), or three #f for an ordinary position
(define (decode-position n)
  (cond
    [(and (exact-integer? n) (>= n PER-SNIP))
     (define-values (snip rest) (quotient/remainder n PER-SNIP))
     (define-values (hole offset) (quotient/remainder rest PER-HOLE))
     (values (sub1 snip) hole offset)]
    [else (values #f #f #f)]))
