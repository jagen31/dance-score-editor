# score-dance-editor

Two embedded [DrRacket](https://docs.racket-lang.org/drracket/) editors — a
little **musical score** and a single **dance pose** (a tonart *arm-diagram*) —
that you insert right into the definitions window, edit graphically, and turn
into the equivalent tonart art code.

## Install

From this directory:

```sh
raco pkg install
```

Restart DrRacket. A new **Insert Art** menu appears.

## Use

- **Insert Art ▸ Score editor** drops a staff into your file. Click a cell to
  toggle a note; columns are beats, rows are diatonic steps (the five lines are
  the treble staff, E4–F5).
- **Insert Art ▸ Dance pose** drops a stick figure. Click the left/right half to
  point that arm at the clock position of your click (12 = up, 3 = right,
  6 = down, 9 = left); click the label strip at the bottom to cycle the facing.
- **Insert Art ▸ Copy selected editor's art code** puts the selected editor's
  code on the clipboard, e.g.

  ```
  at [interval 0 1]: note e 0 4
  at [interval 1 2]: note g 0 4
  ```

  or

  ```
  arm-diagram 9 3
  facing left
  ```

Both editors **persist in the saved file** and reopen as editors. When the
program runs, an editor stands for the music (or pose) it holds.

## Scores as text

A saved editor makes the whole file WXME, DrRacket's own format, which `grep`,
`git diff` and other editors can't read. A score can also be written as text:

```
import:
  tonart4 open
  score_dance_editor/score open

define_art verse:
  score:
    pre:
      tempo 100
    notes melody:
      at [interval 0 1]: note c 0 4
    viewer ~muted:
      chorus
```

It plays exactly as the editor does. In DrRacket, opening a text file shows each
`score:` block as an editor, and saving writes the editors back as text. New
programs are saved this way too, with the import added. A WXME file stays WXME
until you convert it, or use **File ▸ Save Other ▸ Save Definitions As Text…**

To keep a score as text, use **Insert Art ▸ Convert editor → syntax**, or write
`score ~text:` yourself. It plays the same, and opens as text every time. Select
it and use **Convert selection → editor** to get the editor back.

If a score can't be shown as an editor, it is left as text. If one can't be
saved as text, DrRacket asks before saving as WXME instead.

To convert a file either way:

```sh
racket -l score_dance_editor/convert song.rhm
```

This writes `song-text.rhm`, or `song-wxme.rhm` if the input is text; give a
second file name to choose another. The input is never changed, and nothing is
written unless the result reads back as the same program and scores.

- The options `~cols`, `~octave`, `~rows`, `~top` and `~muted` keep the editor's
  settings, and are left out at their defaults.
- Code that doesn't parse is kept as `unparsed "..."`.
- A viewer's drawn notes are not saved. Press its refresh button to draw them
  again.
- An editor with "Reflected" checked is written `score_editor:`.
- Scores are the only editors with a text form so far.
