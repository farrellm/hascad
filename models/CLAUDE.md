# Models

Things to print, drawn with the DSL in `src/`. The repository's `CLAUDE.md` has
the layout, the commands and the general conventions.

## What renders what

Each `render` writes to the repository root:

| Module | Files |
|---|---|
| `Gearbox` | `gearbox.scad`: a planetary gearbox that prints assembled |
| `JewelryBox` | `jewelry-box.scad`: the box and its lid; `jewelry-box-drawer.scad`: a drawer, to print twice |
| `Mailbox` | `box.scad`: the box and its door; `flag.scad`: the flag, which snaps in; `hinge-test.scad`: the hinge alone, to print first |
| `Snake` | `snake.scad`: a snake cube puzzle that prints flat and jointed; `snake-solved.scad`: the same folded into its cube, only to look at |
| `SwitchPlate` | `switch-plate.scad`, `switch-plate-gears.scad`, `switch-plate-frame.scad`, `switch-plate-lever.scad`: the four parts of a geared light switch cover; `switch-plate-assembled.scad`: all of them in place, only to look at |
| `SwitchPlateSnap` | The same five files, named `switch-plate-snap…`: `SwitchPlate` held together by snap pins instead of screws |
| `SwitchPlateRocker` | `switch-plate-rocker.scad`, `-gears`, `-frame`, `-plungers` and `-assembled`: the snap version for a rocker switch, with plungers in place of the lever. Its heights are guesses at the rocker; measure before printing |

## Writing a model

- A model is one module with a `render :: IO ()`. Pieces that only it uses go in
  a directory named after it; pieces for any model go in `Component/`.
- To add one, list the module in `hascad.cabal` and its `.scad` files by name in
  `.gitignore`. Not `*.scad`, which would hide new golden files.
- Parts that print separately get a file each.
- Names ending in `1` (`box1`, `drawer1`, `flag1`) are in the pose to print in.
  Model parts where they belong when assembled and closed, and turn them into
  that pose last.
- Set `fa` and `fs` there too. OpenSCAD's defaults are coarse enough to eat into
  clearances.
- Say in a comment which way the model faces, and why a shape is what it is when
  printing or movement decided it.

## Components

- `Component.Hinge` is a print-in-place hinge of five knuckles turning on cones.
  Join `barrel`s at `still` and the `cones` to one part. Cut the cones, with
  clearance, out of the part with `barrel`s at `moving`, and cut room for those
  knuckles out of the still part. `turn` opens it. `JewelryBox` is the simplest
  example.
- `Component.Clevis` is a print-in-place hinge between two bars end to end,
  folding from straight to a right angle. `Component.Swivel` is a print-in-place
  joint that turns all the way round. Each gives a `Part` for either body, so
  `realize (positive body <> fork j)` cuts what it needs; add anything that
  should survive the cut after it. Print both lying down, z up. `Snake` uses
  both.
- `Component.SnapPin` is a split pin with a barb, which holds a part on in
  place of a screw. `realize (positive post <> snapPin p)` bores the post so
  that the prongs are long enough to bend. `SwitchPlateSnap` and
  `SwitchPlateRocker` use it.
- `Component.Gear` makes gears and planetary gearboxes. Read its header before
  changing tooth counts, shifts, helix or backlash: they constrain each other.
- `Component.Rack` is a linear gear for the gears of `Component.Gear`, straight
  or herringbone. Give it the gear's own `Involute` and helix angle, and place
  the gear with `onRack`. The backlash is cut out of the rack.

## Designing for print

- The printer is a Bambu Lab X2D with 0.4 mm nozzles. It prints up to 256 x 256 x
  260 mm with one nozzle, or 235.5 x 256 x 256 mm with both.
- Use 0.3 mm of clearance between parts that print in place. A gearbox with
  0.14 mm fused.
- Keep overhangs to 45 degrees where possible: cones instead of pins and balls,
  octagonal holes instead of round ones in vertical walls.
- The second nozzle can print supports in another material, so a steeper overhang
  is acceptable where supports can be reached. Never rely on them inside a hinge
  or between gears, where they can't be taken out.
- Judge overhangs in the print pose. A floor or wall can become a ceiling there,
  as the front of the jewelry box's tray would if it didn't slope.
- Don't let an inlay fill its recess exactly. OpenSCAD merges the coincident
  faces and can lose the outline; cut the recess 0.01 mm larger.

## Checking a model

Compiling says nothing about whether parts fit. Check with OpenSCAD:

- Intersect the parts with `<&&>` and render the result. "Current top level
  object is empty" means that they don't touch. Do this at several angles for
  anything that turns, and with a part shifted to test its clearance.
- Export the whole model, and check that separate parts are separate solids.
- Look at a picture: `openscad --backend=manifold --render -o out.png in.scad`.
- Use `--backend=manifold` to export 3MF, which keeps colors. STL doesn't.
