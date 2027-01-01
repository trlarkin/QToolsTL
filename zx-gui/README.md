# zx-gui

Slide spiders along their lines in a browser window. Only valid ZX rewrites are
allowed, scalar included.

```
$ cabal run zx-gui
Open http://127.0.0.1:8023 in a browser. Press Ctrl-C here to stop.
```

`cabal run zx-gui -- FILE` opens a circuit, an OpenQASM 2 file, or a saved
derivation. Set `PORT` to use another port. On Linux you may need the zlib
headers first (`sudo apt install zlib1g-dev`).

## What you can do

| Gesture | Result |
| --- | --- |
| Drag a spider along its line | It slides |
| Let go on top of a neighbour of the same colour | They fuse |
| Drag past a neighbour | It passes through, if a rule allows it (below) |
| Drag a two-legged spider past the middle of a Hadamard edge | It changes colour |
| Click a spider or an edge | Every rule that fits it |
| Double-click a spider | It changes colour, and each leg gains or loses a Hadamard |
| Drag a loop around a group, starting on empty space | What the rules can do with that group |
| Turn on **Arrange**, then drag | Moves things freely, for looks only |
| Press **−**, **+** or **Fit** | Zooms. **Fit** keeps the whole diagram in the window until you press it again or zoom, and **100%** is the normal size |

The picture shows the result before you let go, and going back cancels it. One
drag does one step.

| Dragged past | What changes |
| --- | --- |
| Same colour | They commute. The dragged spider keeps its phase and its other legs. |
| Phase 0 and two legs, past anything | It moves to the other side |
| A pi and the other colour, either one dragged | The pi is copied onto the other legs and the other phase is negated |
| A one-legged 0 or pi and the other colour | The state is copied |
| Both phase 0, different colours | Bialgebra |
| Anything else, such as Z(pi/4) and X | It stops, and the note says why |

The command line takes every command of the `zx` REPL, with the same history.

## Code

`app/Main.hs` draws and passes on mouse events, using threepenny-gui.
`ZX.Interact` in `zx-calculus` decides what they mean.

Labels never cover each other or a spider. Where space is tight, a label moves
and gets a thin grey line to what it names. Spiders that would land on top of
each other are pushed apart. The placement code is `ZX.Render.Labels`.
