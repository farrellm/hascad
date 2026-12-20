{-# LANGUAGE BlockArguments #-}

module JewelryBox where

import Duck (duck)
import Graphics.Scad

render :: IO ()
render = do
  writeScad "box.scad" box1
  writeScad "hinge-test.scad" hingeTest
  writeScad "flag.scad" flag1

-- | The box standing on its opening with the door folded right back, flat on
-- the bed: the pose to print in.
box1 :: Form'
box1 =
  let x = 20
      t = 2
      c = 0.3
   in fa 3 . fs 0.3 $
        openingDown do
          color "gold" (body c t x) <||> swing t x pi (door c t x)

-- | The hinge of 'box1' on its own, in the same pose: print this first to see
-- whether the hinge comes free.
hingeTest :: Form'
hingeTest =
  let x = 20
      t = 2
      c = 0.3
      V3 _ _ az = hingeAxis t x
      h = 10
   in fa 3 . fs 0.3 $
        openingDown do
          (body c t x <||> swing t x pi (blank c t x))
            <&&> translate (V3 (x - h / 2) 0 az) (box (V3 h (3 * x) 24))

-- | The flag, a piece of its own, lying on its outside with the peg upright.
flag1 :: Form'
flag1 = fa 3 . fs 0.3 . color "red" $ flag 2 20

-- | Turn a model so that the end facing positive x is on the bed.
openingDown :: Form' -> Form'
openingDown = rotate (pi / 2) (V3 0 1 0)

-- | A solid mailbox: flat sides facing y, arched top towards positive z.
full :: Double -> Form'
full x = mailbox (2 * x) x

-- | 'full' with walls of thickness @t@, open at the positive x end.
hollow :: Double -> Double -> Form'
hollow t x =
  full x
    <-> translate (V3 t 0 0) do
      mailbox (2 * x) (x - t)

-- | 'hollow' with its share of the hinge, the cones the door turns on, and a
-- dimple for the door's catch, and a hole and stops for the flag.
body :: Double -> Double -> Double -> Form'
body c t x =
  union
    ( difference
        ( union
            ( (hollow t x <-> corner)
                : flagStops t x
                : [barrel t x r w y | y <- [-2 * w, 0, 2 * w]]
            )
        )
        ([barrel t x slot w y | y <- [-w, w]] <> [catch c t x 0.15, flagHole t x])
        : cones t x 0
    )
  where
    r = hingeRadius t
    w = knuckle x
    -- The bottom front edge, left to the round knuckles so the door can pass.
    corner =
      translate (hingeAxis t x + V3 r 0 (-r)) do
        box (V3 (2 * r) (2 * x + 1) (2 * r))
    -- Room for the necks of the door's knuckles to turn.
    slot = sqrt (neck t ^ (2 :: Int) + (r + c) ^ (2 :: Int)) + c

-- | The door in its closed position, with a duck inlaid in the outside.
door :: Double -> Double -> Double -> Form'
door c t x =
  color "gold" (blank c t x <-> inlay t x 0.01)
    <||> color "black" (inlay t x 0)

-- | The door without its duck: a plate covering the open end and standing a
-- little proud of the sides and arch, a plug reaching inside @c@ clear of the
-- walls, a catch at the top of the plug, a finger tab, and two hinge knuckles
-- with sockets for the cones of 'body'.
blank :: Double -> Double -> Double -> Form'
blank c t x =
  difference
    (union (panel : concat [[barrel t x r w' y, web y] | y <- [-w, w]]))
    (cones t x c)
  where
    r = hingeRadius t
    w = knuckle x
    w' = w - 2 * c
    V3 ax _ az = hingeAxis t x
    -- As deep as a knuckle, so that both lie on the bed when folded back.
    plug = 2 * r
    lip = 1
    wide = 2 * (x + lip) + 1
    -- Starts above the knuckles, to lie below the box when folded back.
    panel =
      difference
        ( union
            [ translate (V3 (x + t / 2) 0 0) (mailbox t (x + lip)),
              translate (V3 (x + (t - plug) / 2) 0 0) do
                mailbox (plug + t) (x - t - c),
              catch c t x 0,
              translate (V3 (x + t / 2) 0 (x + lip + t / 2)) do
                box (V3 t (0.6 * x) (3 * t))
            ]
        )
        [ translate (V3 x 0 (az + r + c - 2 * r)) do
            box (V3 (8 * r) wide (4 * r))
        ]
    -- Joins a knuckle to the panel above it.
    web y =
      let h = r + 2 * c
       in translate (V3 ax y (az + h / 2)) (box (V3 (2 * neck t) w' h))

-- | The duck, set flush into the outside of the closed door, and grown by @e@
-- on every side. Cut the recess with a slightly grown one: if the duck fills
-- it exactly, OpenSCAD merges the two and loses the outline.
inlay :: Double -> Double -> Double -> Form'
inlay t x e =
  translate (V3 (x + t - depth - e) 0 (x / 8))
    -- Stands the drawing up: its x becomes y, and its y becomes z.
    . rotate (tau / 3) (V3 1 1 1)
    . linearExtrude (depth + 2 * e) False 10 0
    . offsetDelta e False
    $ scale (V2 h h) duck
  where
    depth = 0.6
    h = 1.5 * x

-- | Turn the door open by an angle about the hinge.
swing :: Double -> Double -> Double -> Form' -> Form'
swing t x a =
  translate axis . rotate a (V3 0 1 0) . translate (negate <$> axis)
  where
    axis = hingeAxis t x

-- | The bump that holds the door shut, grown by @e@. It reaches past the plug
-- by twice the clearance and a bit, as the hinge lets the door drop by @c@. A
-- 45 degree cone, so that neither it nor its dimple needs support.
catch :: Double -> Double -> Double -> Double -> Form'
catch c t x e =
  translate (V3 (x - t) 0 (top - h + (h + e) / 2)) do
    cylinder2 (h + e) (tip + h + e * sqrt 2, tip + e * (sqrt 2 - 1))
  where
    tip = 0.4
    root = 0.5
    top = x - t + c + 0.2
    h = 2 * c + 0.2 + root

-- | A cylinder of radius @r@ and width @w@ on the hinge axis, centered at @y@.
barrel :: Double -> Double -> Double -> Double -> Double -> Form'
barrel t x r w y =
  translate (hingeAxis t x + V3 0 y 0) do
    rotate (pi / 2) (V3 1 0 0) (cylinder w r)

-- | The four cones the door turns on, each pointing from a knuckle of the box
-- into one of the door's. At 45 degrees they print without support, where a
-- pin would have to bridge. Cut the sockets with @c@ of clearance, measured
-- square to the slope.
cones :: Double -> Double -> Double -> [Form']
cones t x c =
  [ translate (hingeAxis t x + V3 0 (y - d * w / 2) 0) do
      rotate (-(d * pi / 2)) (V3 1 0 0) do
        translate (V3 0 0 ((len - root) / 2)) do
          cylinder2 (len + root) (base + root, base - len)
  | y <- [-w, w],
    d <- [-1, 1]
  ]
  where
    w = knuckle x
    -- The cone starts inside its own knuckle, to join it solidly.
    root = 0.5
    tip = 0.3
    base = 0.8 * t + c * sqrt 2
    len = 0.8 * t - tip + c

-- | The hinge axis, a radius in from both the bottom of the box and its front
-- rim, so the hinge stays within the outline of the box.
hingeAxis :: Double -> Double -> V3 Double
hingeAxis t x = V3 (x - hingeRadius t) 0 (hingeRadius t - x)

hingeRadius :: Double -> Double
hingeRadius t = 1.25 * t

-- | Half the thickness of the necks joining the door to its knuckles.
neck :: Double -> Double
neck t = 0.75 * t

-- | The width of each of the five hinge knuckles.
knuckle :: Double -> Double
knuckle x = 2 * x / 5

-- | A mailbox of length @l@ along x, with an arch of radius @r@ on walls of
-- height @r@. The arch is centered on the origin.
mailbox :: Double -> Double -> Form'
mailbox l r =
  translate (V3 0 0 (-r / 2)) do
    box (V3 l (2 * r) r)
    <||> rotate (pi / 2) (V3 0 1 0) do
      cylinder l r

-- | Where the flag turns, on the outside of the wall facing positive y. Near
-- enough to the front to lie back along the wall when lowered, and far enough
-- behind the door for the peg to miss its plug.
flagPivot :: Double -> V3 Double
flagPivot x = V3 (0.4 * x) x (-(0.3 * x))

-- | The hole for the flag's peg. An octagon, with a flat uppermost as the box
-- prints, so that it needs no support.
flagHole :: Double -> Double -> Form'
flagHole t x =
  translate (flagPivot x) . rotate (pi / 2) (V3 1 0 0) . rotate (pi / 8) (V3 0 0 1) $
    fn 8 (cylinder (3 * t) ((pegRadius t + fit) / cos (pi / 8)))
  where
    -- Between the peg and each flat: snug, for the flag to stay where it is put.
    fit = 0.1

-- | Two stops on the outside of the wall, one in front of the flag when it is
-- upright and one under it when it lies back.
flagStops :: Double -> Double -> Form'
flagStops t x =
  translate (flagPivot x) do
    translate (V3 reach 0 (flagHub t + 2.25)) stop
      <||> translate (V3 (-12) 0 (-reach)) (rotate (pi / 2) (V3 0 1 0) stop)
  where
    stop = flagStop t
    gap = 0.1
    reach = flagArm t / 2 + gap

-- | A stop on a wall facing positive y. Its flat face, towards negative x, is
-- for the flag to rest on; the other sides slope down to the wall at 45
-- degrees, so that it needs no support.
flagStop :: Double -> Form'
flagStop t =
  linearExtrude long True 2 0 (ramps 0 0.8 0 slope)
    <&&> rotate (pi / 2) (V3 0 1 0) do
      linearExtrude long True 2 0 (ramps (-0.75) 0.75 slope slope)
  where
    long = 10 * t
    -- Less than half as proud of the wall as the flag, and sunk halfway into it.
    proud = 0.6 * t
    sunk = t / 2
    slope = proud + sunk
    -- A top from @a@ to @b@, spreading by @l@ and @r@ down to its foot.
    ramps a b l r =
      convex [V2 (a - l) (-sunk), V2 (b + r) (-sunk), V2 b proud, V2 a proud]

-- | A flag pointing along positive y, lying on its outside with its peg
-- upright at the origin. The top of the plate goes against the wall.
flag :: Double -> Double -> Form'
flag t x =
  union
    [ difference
        ( union
            [ cylinder' thick hub,
              translate (V3 (-arm / 2) 0 0) (box' (V3 arm len thick)),
              translate (V3 (-arm / 2) (len - 0.5 * x) 0) do
                box' (V3 (0.45 * x) (0.5 * x) thick)
            ]
        )
        -- Lets the prongs of the peg flex along some of the plate's thickness.
        [translate (V3 0 0 skin) (cylinder' thick (pegRadius t + 1))],
      translate (V3 0 0 skin) (peg t (thick - skin))
    ]
  where
    thick = 1.5 * t
    skin = 1
    hub = flagHub t
    arm = flagArm t
    len = 1.4 * x

-- | The radius of the flag's round end.
flagHub :: Double -> Double
flagHub t = pegRadius t + 2.5

-- | The width of the flag's arm.
flagArm :: Double -> Double
flagArm t = 2.5 * t

-- | A round peg split into two prongs, with a barb to snap behind a wall of
-- thickness @t@ that starts @root@ above its foot.
peg :: Double -> Double -> Form'
peg t root =
  (cylinder' shaft r <||> barb)
    <-> translate (V3 0 0 shaft) (box (V3 (1.2 * r) (4 * r) (4 * shaft)))
  where
    r = pegRadius t
    shaft = root + t + 0.2
    lip = 0.4
    lead = 1
    -- Only as wide as the split, or its ends would not squeeze through.
    barb =
      translate (V3 0 0 shaft) do
        ( cylinder2' lip (r, r + lip)
            <||> translate (V3 0 0 lip) (cylinder2' lead (r + lip, r + lip - lead))
          )
          <&&> box (V3 (4 * r) (1.2 * r) (4 * r))

pegRadius :: Double -> Double
pegRadius t = 1.5 * t
