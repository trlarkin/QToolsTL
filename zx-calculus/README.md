# zx-calculus

Write a quantum circuit, turn it into a ZX diagram, and change the diagram
using only valid ZX rules.

```
$ cabal run zx
zx> circuit cx 0 1; cx 0 1
zx> moves
zx> do 1
zx> fuse e4
zx> hopf e2 e5
zx> check
Equal to the circuit's unitary, scalar included.
zx> save cancel.zx
```

`cabal run zx -- FILE` opens a circuit, an OpenQASM 2 file, or a saved
derivation. Type `help` for every command. Tab completes commands and file
names.

## Display

`set display` picks how the diagram is shown after each change. A leading colon
is fine too, as in `:set display svg`.

| Setting | What you get |
| --- | --- |
| `text` | A drawing in the terminal, then every node and edge. Hadamard edges are dotted, or `~~` in the list. |
| `svg` | `zx-view.svg` in the current folder. Open `zx-view.html` in a browser once and it follows every change. |
| `tikz` | TikZ code for LaTeX |
| `off` | Nothing; type `show` when you want it |

The scalar is under every picture and drawing. `export FILE.svg`, `.tex` or `.tikz` writes one picture.

## Saved derivations

A saved file is the circuit and then one step per line. A step can hold several
rules, as in `fuse e3; unid n2`; they are undone together. Loading it applies every
rule again, so a file with an invalid step is refused.

## Modules

| Module | What it does |
| --- | --- |
| `ZX.Phase`, `ZX.Scalar` | Exact angles `a·π + b` and exact scalars `√2^k · exp(iφ)` |
| `ZX.Diagram` | Read-only view of a diagram, and `build` |
| `ZX.Rules` | The base rules, and the only code that edits a diagram |
| `ZX.Actions` | Composite actions, each one a list of base rules |
| `ZX.Rewrite` | Both together: `apply` and `validRewrites` |
| `ZX.Session` | A derivation: circuit, current diagram, undo, redo, save and load |
| `ZX.Interact` | What sliding a spider and circling a group mean, for `zx-gui` |
| `ZX.Repl` | The commands. `app/Main.hs` adds the terminal. |
| `ZX.Layout.Circuit` | What `tidy` does: wires run level, and the links between them stand upright where they can |
| `ZX.Layout`, `ZX.Render.*` | Where to draw each node, and the text, SVG and TikZ pictures |
| `ZX.Parse`, `ZX.Circuit.Parser`, `ZX.Rewrite.Text` | Parsec parsers |
| `ZX.Semantics` | The matrix of a diagram |
| `ZX.Circuit`, `ZX.Circuit.*` | Circuits, their matrix, and conversion to ZX |

`ZX.Diagram.Internal` can edit a diagram freely, so the package does not expose
it. Code outside the package can change a diagram only through `apply`, which
returns an error when a rule does not fit.

## Rules

`ZX.Rules` holds the base rules. Each is an exact equation, global scalar
included, and works in both directions.

| Equation | Rules |
| --- | --- |
| Fusion | `Fuse`, `Unfuse` |
| Identity | `RemoveIdentity`, `InsertIdentity` |
| Colour change | `ColourChange` |
| Copy | `CopyZero`, `GatherZeros` |
| Bialgebra | `Bialgebra`, `GatherBialgebra` |
| Pi copy | `PiCopy`, `GatherPi` |
| Euler decomposition of Ĥ | `Euler`, `GatherEuler` |
| Scalars | `RemoveScalar` (a spider without legs is a number) |

`ZX.Actions` builds everything else from these: `Hopf`, `AddPair` (Hopf in
reverse), `RemoveLoop`, `CopyState` and `GatherStates` (which allow π states),
and `SwapState` (a ±π/2 state in the other colour). An action only names base
rules, so it cannot make a diagram wrong. `expand hopf e2 e5` lists them.

The base set is small, but it has not been proved minimal. The Euler rule is needed: without it no sequence of the others turns
π/2 spiders into a Hadamard (Duncan and Perdrix, arXiv:0902.0500).

## Circuits

Gates: `h x y z s sdg t tdg p rz rx cx cz swap ccx`. Angles such as `3*pi/4` and
`0.3` (radians) are kept exactly. Input is the short form `h 0; cx 0 1`, or the
part of OpenQASM 2 that uses these gates and one register.

### States and measurements

A qubit is an open input unless you `init` it, and an open output unless you
measure it.

| Statement | Meaning |
| --- | --- |
| `init 1` | Start qubit 1 in \|0⟩. Also `init 1 \|1>`, `\|+>` and `\|->`. |
| `measure 0 -> a` | End qubit 0 and call the result `a`. `measurex` uses the X basis. |
| `x 2 if a` | Apply the gate only when `a` is 1 |
| `ccx 0 1 2 if a and not (b xor c)` | The same for a condition on several results |
| `project 0 <0\|` | End qubit 0 with a known result (postselection) |

In the diagram a result `a` stays unknown: it is the phase `aπ`. A derivation
therefore holds for every outcome, and `check` compares them all. The matrix for
an outcome is not normalised, so its size gives the probability.

Teleportation, reduced to a plain wire, is in `examples/teleportation.zx`:

```
cabal run zx -- zx-calculus/examples/teleportation.zx
```

Every gate can depend on results, but `init`, `measure` and `project` cannot. To
choose the basis of a measurement, put a conditional rotation before it. In a
condition `not` binds tightest, then `and`, `xor` and `or`.

A conditional gate becomes the same diagram for every outcome, with phases that
are 0 when the gate is off: `s 0 if a` is the phase `a*pi/2`, and `t 0 if a and
b` is `a*b*pi/4`. `examples/t-injection.zx` uses this to prove that a T state, a
measurement and `s 0 if a` make a T gate.

From OpenQASM, `creg`, `reset` and
`if (c==1)` are not read yet.

## Tests

`cabal test zx-calculus` compares the matrix before and after each rule on
random diagrams, and each converted circuit with its unitary. It also covers
undo, saved files, the pictures and the commands.

## References

- J. van de Wetering, *ZX-calculus for the working quantum computer scientist*, arXiv:2012.13966
- R. Duncan and S. Perdrix, *Graph states and the necessity of Euler decomposition*, arXiv:0902.0500
- M. A. Nielsen and I. L. Chuang, *Quantum Computation and Quantum Information*, Fig. 4.9 (Toffoli circuit)
