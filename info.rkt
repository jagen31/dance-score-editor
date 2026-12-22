#lang info

(define collection "score_dance_editor")

;; shrubbery-lib supplies the parser used by each snip's read-special and by the
;; editor's art language (emit.rkt).  programmart supplies the shared ChucK-MIDI
;; generator (private/chuck-midi.rkt) the score snip's playback rides.  tonart4
;; supplies the Art-4 forms `score_editor.rhm`'s `unwrap_editor` rewriter builds on.
(define deps '("base" "gui-lib" "draw-lib" "pict-lib" "jongle-lib" "drracket-plugin-lib" "shrubbery-lib"
               "wxme-lib" "programmart" "tonart4"))
(define build-deps '())

(define version "0.0.1")
(define pkg-desc
  "Embedded DrRacket editors for a musical score and a dance (arm-diagram) pose.")
(define license '(MIT))

;; the kinds of track this package adds to the score (see kind.rkt)
(define score-kinds '(("kinds/music.rkt" notes viewer) ("kinds/dance.rkt" dance) ("kinds/juggle.rkt" juggle)))

;; the DrRacket tool: adds an "Insert" menu with the two editor snips.
(define drracket-tools '(("tool.rkt")))
(define drracket-tool-names '("Score & Dance Editor"))
(define drracket-tool-icons '(#f))
