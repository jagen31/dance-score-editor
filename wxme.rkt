#lang racket/base

;; Make the score/dance snips readable OUTSIDE DrRacket.  The snips register only
;; live snip classes (get-the-snip-class-list), which DrRacket consults but the
;; headless wxme reader -- used when a composition is compiled or loaded in the
;; render subprocess -- does not.  The headless reader resolves a snip's classname
;; to a library path providing `reader`; these classnames are plain names (kept
;; stable so existing files still open in DrRacket), so they must be mapped.
;;
;; Require this module before loading a composition that embeds the editors (the
;; render subprocess does), so the mapping is in place when the file is read.
;;
;; wxme's exported `register-lib-mapping!` can't be used: its contract declares
;; the target `string?`, but the implementation requires a `(lib ...)` list (the
;; form its own built-in mappings pass), so every external call is rejected one
;; way or the other.  Reach the module-internal binding, which takes the list.

(require wxme)

(define register-lib-mapping!
  (parameterize ([current-namespace (module->namespace 'wxme/wxme)])
    (namespace-variable-value 'register-lib-mapping! #t)))

(register-lib-mapping! "score-dance-editor:score" '(lib "wxme-score.rkt" "score_dance_editor"))
(register-lib-mapping! "score-dance-editor:dance" '(lib "wxme-dance.rkt" "score_dance_editor"))
