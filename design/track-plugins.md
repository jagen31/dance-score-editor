# Kinds of track as plugins

**On hold.** The editor stays one piece for now; this was tried in 9b26204
and reverted in 34c1093.

The score editor is a timeline of art with five kinds of track built in:
notes, viewer, dance, juggle and code. This makes them plugins, each in the
repository of the library whose art it writes, so the editor itself needs
only facade.

| kind   | writes           | lives in                            |
|--------|------------------|-------------------------------------|
| code   | any art          | the editor                          |
| notes  | `note`           | tonart4's repo, `tonart4-score`     |
| viewer | (realized music) | tonart4's repo, `tonart4-score`     |
| dance  | `arm_diagram`    | tanzart's repo, `tanzart-score`     |
| juggle | `arms`, `throw`  | jongle's repo, unpublished          |

It stays "score": the `score:` head, the menu, and the
`score_dance_editor` collection, which files import.

## The core provides shapes; a plugin fills in the domain

Every kind today is a `case` arm in about 60 places (data, art, text, saving,
height, drawing, mouse). But there are only three shapes of track:

| shape      | what's on it                                         | kinds          |
|------------|------------------------------------------------------|----------------|
| **column** | one item per beat; click to change it, right-click to delete | dance, juggle |
| **grid**   | items on rows, each spanning columns                 | notes, viewer  |
| **span**   | text spanning columns                                | code           |

The core owns each shape: the cells and how they are drawn, placing,
dragging, resizing and deleting, selection and the marquee, undo, slicing for
the loop, the last column used, and the `at [interval a b]: …` around each
item, both written and read back. A plugin says only what one item is.

This is what makes separate repositories light. What changes most often
(gestures, undo, scrolling, theming, saving) is in the shapes, so it changes
in one repository without touching tonart4 or tanzart.

## Writing a plugin

A plugin is one module with no `racket/gui`. It draws with picts, which the
core places, scales and colours from the theme, and it answers clicks as
plain coordinates. So the same module serves DrRacket, the background check
and the headless reader.

Shapes take keyword arguments, and every argument but the domain's own has a
default, so a feature added to the core later breaks no plugin that doesn't
use it. They are callable from Rhombus as they are, so a plugin can be a
`.rhm` file like the rest of its library.

**Dance**, a column kind:

```racket
(column-kind
 #:name 'dance
 #:new-item   (λ () (pose 12 12 'towards))
 #:item->art  (λ (p) (format "at [facing ~a]: arm_diagram ~a ~a" …))  ; the core adds the interval
 #:art->item  read-pose      ; given the body inside the interval; raises on
                             ; anything it has no place for, never drops it
 #:item->pict pose-pict      ; (item width height colours) -> pict
 #:click      next-pose)     ; (item x y) -> item, x and y within the picture
```

**Notes**, a grid kind:

```racket
(grid-kind
 #:name 'notes
 #:label 'voice                ; `notes melody:` is `at [voice melody]: …`
 #:rows pitch-rows             ; row <-> pitch, with the C lines marked
 #:new-item (λ () 0)           ; an item is a note's accidental
 #:item->art  (λ (row acc) (format "note ~a ~a ~a" …))
 #:art->item  read-note        ; -> (values row acc)
 #:item-label accidental-text  ; drawn on the note's bar
 #:click      (λ (acc shift?) (if shift? (sub1 acc) (add1 acc)))
 #:shift (list "oct" 7)        ; the −/+ buttons move every row by 7
 #:rest "music_rest")          ; written where nothing sounds, skipped on reading
```

**Viewer** is not a kind of its own but a grid option: a grid filled by
realizing code instead of by clicking.

```racket
(grid-kind #:name 'viewer #:rows pitch-rows #:item-label accidental-text
           #:realize realize-notes)   ; code -> (listof (list col span row item))
```

The core gives it its code editor, ⟳ and "ref-only".

**Code** is the span kind, in the core.

## Two things the core does that make this possible

**A kind's text is its art.** A `notes` block's body is the `note` art it
plays; a `dance` block's is its `arm_diagram` art. So `score.rhm`, which turns
`score:` into art, needs nothing from a kind but what its label means.

**Scores are saved as text** (done, step 1). A score in a WXME file saves its
`score:` text and its code exactly as typed, so no plugin ever needs a save
format. Files saved before keep opening through the old reader, frozen.

## Finding plugins

Like DrRacket tools. A package says in its `info.rkt`:

```racket
(define score-kinds '(("score-kinds.rkt" notes viewer)))
(define score-players '(("player.rkt" player)))
```

The core collects these with `find-relevant-directories` and
`get-info/full`. Installing a package adds its "+ name" buttons; nothing in
the editor changes.

**A kind that isn't installed** is not an error. Its block is kept verbatim
as an opaque track: shown as read-only text, saved back unchanged, and still
part of the program's art. A score with a juggle track opens fine without
jongle and loses nothing.

## Playback is a plugin too

▶ ■, record, tempo and the metronome are music, so `tonart4-score` provides
a **player**: toolbar buttons, and a procedure given the art of the tracks
whose kinds say they sound. With no player installed there are no transport
buttons.

## Packages

| package          | repo     | depends on                 |
|------------------|----------|----------------------------|
| `score-editor-lib` | the editor's | facade, gui, drracket-plugin |
| `score-editor`   | the editor's | the lib and its docs     |
| `tonart4-score`  | tonart4's | `score-editor-lib`, tonart4 |
| `tanzart-score`  | tanzart's | `score-editor-lib`, tanzart |

`tonart4-lib` and `tanzart-lib` never depend on the GUI; the realizer
subprocess, the doc builds and headless use load them without it.

## Compatibility

Dance's text puts the facing outside the interval today
(`at [facing left]: at [interval 0 0.25]: …`). With the core adding the
interval, new saves put it inside. Both mean the same, and the reader
accepts both, but a file changes shape the next time it is saved.

## Steps, each its own commit, tests passing after each

1. ~~Save scores as text (version 11), keeping the reader for ≤ 10.~~
2. The three shapes and the registry in the core; the five kinds rewritten
   as instances of them, still in this repository; opaque tracks for a
   missing kind.
3. The theme's colours throughout, so nothing is hardcoded.
4. Playback as a player.
5. Move the plugins to their repositories: `tonart4-score`, `tanzart-score`,
   and juggle to jongle.
6. Docs, then release.
