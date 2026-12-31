# hascad

A Haskell DSL that generates OpenSCAD source, and the models built with it. See
`README.md` for the language itself.

## Layout

- `src/` — the DSL, `Graphics.Scad.*`. `Graphics.Scad` re-exports all of it.
- `models/` — things drawn with it:
  - `Gearbox`, `JewelryBox`, `Mailbox`, `Snake`, `SwitchPlate`,
    `SwitchPlateSnap`, `SwitchPlateRocker` — one module for each model, at the top
    level.
  - `Component/` — pieces for any model to use: `Component.Gear`,
    `Component.Rack`, `Component.Hinge`, `Component.Clevis`,
    `Component.Swivel`, `Component.SnapPin`.
  - `Mailbox/` — pieces of one model only go in a directory named after it, as
    `Mailbox.Duck` does.
- `examples/` — demonstration models, used by the `hascad` executable and by the
  tests.
- `test/` — hspec. `test/golden/planetary.scad` is the expected output of
  `model7` in `examples/Example.hs`.

`src` and `models` are two source directories of one library, which is what lets
ghcid reload both. Don't split them into separate components. A new module has to
be listed in `hascad.cabal`.

## Commands

```
cabal build all
cabal test
ghcid --test JewelryBox.render     # re-render a model on every save
ormolu --mode inplace FILE.hs
```

CI fails on warnings and on formatting. To check both:

```
cabal test all --enable-tests --flags=+werror
ormolu --mode check $(git ls-files '*.hs')
```

## Conventions

- The Prelude is relude. Name new functions and operators so that they don't
  clash with relude or base, rather than hiding imports.
- Lengths are in millimetres and angles in radians.
- `cube`, `box` and `cylinder` are centered; `cube'`, `box'` and `cylinder'`
  aren't.

See `models/CLAUDE.md` before adding or changing a model: how the modules are
put together, designing for print, and checking that parts fit.
