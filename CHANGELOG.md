# Revision history for hascad

## 0.1.0.0 -- unreleased

* Added `Component.Rack`, a linear gear that meshes with the spur and
  herringbone gears of `Component.Gear`, and `onRack` to place a gear on it.
* Added `color`, which renders OpenSCAD's `color()` and survives 3MF export for
  multi-material printing.  A `Color` is a `Paint` (a CSS name or hex string, or
  `rgb` components) and an `alpha`; string literals are opaque CSS colors.
  Coloring a `Part` paints its material and leaves its cuts uncolored.
* **Breaking:** the union and intersection operators are now `<||>` and `<&&>`
  (formerly `<+>` and `<#>`); `<->` is unchanged.
* Added `Part`, a lawful monoid of signed models: `positive` adds material and
  `negative` cuts everything to its left, so `realize (positive x <> positive y)`
  is `x <||> y` and `realize (positive x <> negative y)` is `x <-> y`.
* Port of the `scad` package: a dimension-indexed DSL for generating OpenSCAD
  source, with automatic sharing of repeated geometry, and involute spur and
  planetary gears.
* Effects are handled by `effectful` rather than `polysemy`.
* Fixed two renderings that OpenSCAD rejected: `rotate` about an axis in two
  dimensions emitted `rotate([a = .., v = ..])`, and a single-element `paths`
  argument to `polygon` was emitted unwrapped.
* Module declarations are emitted in the order they are created, rather than in
  an order derived from comparing their bodies.
* `Component.Gear` describes gears by tooth count rather than pitch radius.
  `tooth` and `gear` take an `Int`; `Planetary` carries `sunTeeth`,
  `planetTeeth`, `backlash` and `height` in place of `rSun`, `rPlanet`,
  `planetOffset` and the height argument to `planetary`, and the ring's tooth
  count is derived by `ringTeeth`.  A radius that was not an exact multiple of
  half the module used to yield teeth that did not close the circle.
* Fixed teeth that were disconnected from the root of the gear whenever the
  base circle fell outside the root circle, which is the case at conventional
  pressure angles and tooth counts.  The flank is now extended radially inward
  to the root.
* Each planet is nudged to the *nearest* angle at which both of its meshes
  agree, rather than to one up to a tooth and a half away.
* Added `defaultInvolute`, `internal`, `herringbone`, `flank` and the derived
  radii `pitchRadius`, `baseRadius`, `rootRadius` and `tipRadius`.
* `herringbone` derives its own slice count from the ambient `$fa` and `$fs`
  instead of leaving it to whatever `slices` happened to be in scope.  It draws
  a 45° helix, so a small gear twists a long way -- the `Gearbox` model's planets
  turn 50.93° over each half -- and at `slices = 10` that put more rotation
  between one slice and the next than a tooth spans at its tip, which rendered
  the teeth as a stack of torn scales.  An explicit `slices` still wins.
* `herringbone` meets its two halves exactly on `z = 0`.  They used to be
  extruded a hair tall and sunk half of that, overlapping by 10µm so the union
  had something to bite on; but across the overlap the two twisted surfaces
  diverge, and the mesher rings every tooth of every gear with needle
  triangles.  On the `Gearbox` model at a 10° helix that was 1862 such faces
  totalling 0.00067mm², 389 of them with no area at all, and a mesh 28% larger
  than it needed to be.  Each half is now extruded to exactly half the height,
  so a rendered gearbox no longer carries the fudge in its extrude heights or
  its twists.
* The herringbone helix angle is configurable.  `Planetary` carries a
  `helixAngle`, in radians, and `Nothing` is the 45° helix that was drawn
  before, so an existing gearbox is unchanged.  A shallower helix twists a
  small gear less far -- and asks less of the slicing -- while a steeper one
  buys more overlap.  Added `helixTwist`, which is the twist one half turns
  through.
  **`herringbone`'s second argument is now that signed angle, not a `1` or
  `-1` hand.**  `tan` is odd, so the sign carries the hand by itself, but the
  type is the same `Double` it always was: a call written against the old
  meaning still compiles and asks for a helix of one radian.
  The tooth profile is twisted as it is extruded, so an `Involute` describes
  the gear in the transverse plane; the normal-plane module and pressure angle
  a hob would be cut to are smaller by `cos beta`.
* Teeth may be profile shifted.  `Involute` carries a `shift`, in modules,
  which moves that gear's root and tip out and fattens its tooth at the pitch
  circle without touching the pitch or base circles; `defaultInvolute` sets it
  to zero, so an unshifted model renders exactly as before.  `minShift` gives
  the least shift that avoids undercutting, and `tipThickness` the land left at
  the tip, which is what bounds a shift from above; `ringTipThickness` is the
  same bound for a ring, whose teeth point inward and so thin toward their
  innermost radius rather than their outermost.  Added `shifted`,
  `toothThickness`, `invol`, `invInvol` and `workingAngle`.
* `Planetary` carries `sunShift` and `planetShift`, and `planetary` lays the
  gearbox out at the centre distance the shifts imply rather than at the
  reference one.  The ring's shift is derived, not given: a planet's two meshes
  are one physical gap, so both must run at the same working angle, which
  forces `ringShift = sunShift + 2 planetShift` — the identity `ringTeeth`
  already obeys in teeth.  Shifting also throws the root clearance out, by
  `tipShortening` modules: an external mesh loses that much, so the sun and the
  planets each give it back off the tip, while an internal mesh gains it, so
  the ring is cut the other way — its root back over the planets' already
  shortened tips, and its own teeth a shortening further in.  Added
  `ringShift`, `centerDistance` and `tipShortening`.
* Added `fragments` and `extrudeSlices` to `Graphics.Scad.Facet`, which
  reimplement OpenSCAD's own fragment rule for the geometry hascad has to
  resolve itself, and `askFacet` for reading the settings in scope.
* `backlash` names the gap a print gets rather than the offset the
  cross-section is cut with.  It was applied straight to the planet's
  transverse profile, but `herringbone` twists that profile into a helicoid, so
  the gap it opened across the surface was only `cos beta` of what was asked
  for — and less again at the tip, because `helixTwist` pins the twist to the
  pitch radius and the local helix angle therefore grows with the radius.  On
  the `Gearbox` model that was the worst case and the printed one: a 45° helix on
  a planet whose tip stands half again its pitch radius out turned 0.2mm of
  asked-for clearance into 0.14mm measured across the rendered mesh, and a
  planet came off the bed fused to the ring.  `transverseBacklash` divides it
  back out at the tip, so an existing gearbox opens up by `1 / cos` of the helix
  angle there unless its helix is zero, at which the correction is exactly one.
* Added `phi` beside `tau`.
