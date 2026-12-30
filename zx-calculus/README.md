# zx-calculus

Write a quantum circuit, turn it into a ZX diagram, and change the diagram
using only valid ZX rules. This is the engine; the REPL and the drag interface
will be built on it.

```
$ cabal repl zx-calculus
ghci> import ZX.Circuit.Parser
ghci> import ZX.Circuit.Convert
ghci> import ZX.Diagram
ghci> import ZX.Rewrite
ghci> let Right d = parseCircuit "cx 0 1; cx 0 1" >>= fromCircuit
ghci> mapM_ print (validRewrites d)
ghci> let Right d' = apply (Fuse (mkEdgeId 3)) d
```

## Modules

| Module | What it does |
| --- | --- |
| `ZX.Phase`, `ZX.Scalar` | Exact angles `a·π + b` and exact scalars `√2^k · exp(iφ)` |
| `ZX.Diagram` | Read-only view of a diagram, and `build` |
| `ZX.Rewrite` | The rules: `apply` and `validRewrites` |
| `ZX.Semantics` | The matrix of a diagram |
| `ZX.Circuit` and `ZX.Circuit.*` | Circuits, parser, matrix, and conversion to ZX |

`ZX.Diagram.Internal` can edit a diagram freely, so the package does not expose
it. Code outside the package can change a diagram only through `apply`, which
returns an error when a rule does not fit.

## Rules

`Fuse`, `Unfuse`, `RemoveIdentity`, `InsertIdentity`, `RemoveLoop`,
`ColourChange`, `PiCopy`, `CopyState`, `Bialgebra`, `Hopf`. Each is an exact
equation, global scalar included. Not here yet: the reverse directions of
`PiCopy`, `CopyState`, `Bialgebra` and `Hopf`.

## Circuits

Gates: `h x y z s sdg t tdg p rz rx cx cz swap ccx`. Angles such as `3*pi/4` and
`0.3` (radians) are kept exactly. Input is the short form `h 0; cx 0 1`, or the
part of OpenQASM 2 that uses these gates and one register.

## Tests

`cabal test zx-calculus` compares the matrix before and after each rule on
random diagrams, and compares each converted circuit with its unitary.

## References

- J. van de Wetering, *ZX-calculus for the working quantum computer scientist*, arXiv:2012.13966
- M. A. Nielsen and I. L. Chuang, *Quantum Computation and Quantum Information*, Fig. 4.9 (Toffoli circuit)
