#lang racket/base
(require "chuck-audio.rkt")
(printf "=== score_editor art (self-render + appended unwrap_editor) ===\n")
(define-values (t e) (realize-art->notes "score_editor:\n  ix__:\n    notes melody:\n      at [interval 0 1]: note c 0 4\n    code melody:\n      at [interval 4 8]:\n        quoted_art:\n          note e 0 5"))
(printf "tuples=~s err=~a\n" t (if e (substring e 0 (min 200 (string-length e))) e))
(printf "=== flat art (unwrap no-op) ===\n")
(define-values (t2 e2) (realize-art->notes "at [interval 0 1]: note c 0 4"))
(printf "tuples=~s\n" t2)
