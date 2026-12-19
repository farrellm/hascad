{-# LANGUAGE BlockArguments #-}

module JewelryBox where

import Duck (duck)
import Graphics.Scad

render :: IO ()
render = do
  writeScad "box.scad" box1
  writeScad "hinge-test.scad" hingeTest

-- | The box with its door lying open, flat on the bed: the pose to print in.
box1 :: Form'
box1 =
  let x = 20
      t = 2
      c = 0.3
   in fa 3 . fs 0.3 $
        color "gold" (body c t x) <||> swing t x (pi / 2) (door c t x)

-- | The hinge of 'box1' on its own, in the same pose: print this first to see
-- whether the hinge comes free.
hingeTest :: Form'
hingeTest =
  let x = 20
      t = 2
      c = 0.3
      V3 ax _ _ = hingeAxis t x
      h = 10
   in fa 3 . fs 0.3 $
        (body c t x <||> swing t x (pi / 2) (blank c t x))
          <&&> translate (V3 ax 0 (h / 2 - x)) (box (V3 24 (3 * x) h))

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
-- dimple for the door's catch.
body :: Double -> Double -> Double -> Form'
body c t x =
  union
    ( difference
        (union (hollow t x : [barrel t x r w y | y <- [-2 * w, 0, 2 * w]]))
        ([barrel t x (r + c) w y | y <- [-w, w]] <> [catch c t x 0.15])
        : cones t x 0
    )
  where
    r = hingeRadius t
    w = knuckle x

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
    V3 _ _ az = hingeAxis t x
    plug = 1.5 * t
    lip = 1
    wide = 2 * (x + lip) + 1
    -- Clear of the box's knuckles, which the door turns around, and with
    -- nothing below the axis, which would swing into the floor of the box.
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
        [ barrel t x (r + c) wide 0,
          translate (V3 x 0 (az - r)) (box (V3 (4 * r) wide (2 * r)))
        ]
    -- Joins a knuckle to the plate above it.
    web y =
      let h = r + 2 * c
       in translate (V3 (x + t / 2) y (az + h / 2)) (box (V3 t w' h))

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
-- by twice the clearance and a bit, as the hinge lets the door drop by @c@.
catch :: Double -> Double -> Double -> Double -> Form'
catch c t x e =
  translate (V3 (x - t / 2 - 0.5) 0 (x - t + c + 0.2 - 1)) (sphere (1 + e))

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
    base = t + c * sqrt 2
    len = t - 0.3 + c

-- | The hinge axis, a radius in from both the bottom of the box and the front
-- of the door, so the door opens to lie level with the bottom of the box.
hingeAxis :: Double -> Double -> V3 Double
hingeAxis t x = V3 (x + t - hingeRadius t) 0 (hingeRadius t - x)

hingeRadius :: Double -> Double
hingeRadius t = 1.5 * t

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
