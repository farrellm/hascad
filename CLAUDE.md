# hascad

A Haskell DSL that generates OpenSCAD source, and the models built with it. See
`README.md` for the language itself.

## Layout

- `src/` — the DSL, `Graphics.Scad.*`. `Graphics.Scad` re-exports all of it.
- `models/` — things drawn with it:
  - `Gearbox`, `JewelryBox`, `Mailbox` — one module for each model, at the top
    level.
  - `Component/` — pieces for any model to use: `Component.Gear`,
    `Component.Hinge`.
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
- Each model has a `render :: IO ()` that writes its `.scad` files to the
  repository root. They are generated: list them by name in `.gitignore`, not as
  `*.scad`, which would hide new golden files.
- `box1` in a model is the pose it prints in. Model parts where they belong when
  assembled and closed, and turn them into that pose last.

## Designing for print

- The target is a 0.4 mm nozzle. Use 0.3 mm of clearance between parts that print
  in place.
- Keep overhangs to 45 degrees where possible: cones instead of pins and balls,
  octagonal holes instead of round ones in vertical walls.
- Don't let an inlay fill its recess exactly. OpenSCAD merges the coincident
  faces and can lose the outline; cut the recess 0.01 mm larger.
- Set `fa` and `fs` for anything with clearances. OpenSCAD's defaults are coarse
  enough to eat into them.

## Checking a model

Compiling says nothing about whether parts fit. Check with OpenSCAD:

- Intersect the parts with `<&&>` and render the result. "Current top level
  object is empty" means that they don't touch. Do this at several angles for
  anything that turns, and with a part shifted to test its clearance.
- Export the whole model, and check that separate parts are separate solids.
- Look at a picture: `openscad --backend=manifold --render -o out.png in.scad`.
- Use `--backend=manifold` to export 3MF, which keeps colors. STL doesn't.
