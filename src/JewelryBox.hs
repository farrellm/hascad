{-# LANGUAGE BlockArguments #-}

-- | A box with a lid on a print-in-place hinge along its back.
--
-- Modelled closed and upright: x runs across, the back is the plane y = 0 with
-- the box in front of it, towards negative y, and it stands on z = 0.
module JewelryBox where

import Graphics.Scad

render :: IO ()
render = writeScad "jewelry-box.scad" box1

-- | The box lying on its back with the lid open at a right angle, flat on the
-- bed beside it: the pose to print in.
box1 :: Form'
box1 = fa 3 . fs 0.3 $ backDown (body <||> open (pi / 2) lid)

-- | Outside dimensions with the lid closed, not counting its finger lip.
width, depth, height :: Double
width = 80
depth = 50
height = 35

-- | Thickness of the walls and the lid.
wall :: Double
wall = 2

-- | Between parts that move against each other.
clearance :: Double
clearance = 0.3

-- | How far past a right angle the lid opens.
past :: Double
past = 10 * pi / 180

body :: Form'
body =
  union
    ( difference
        (union (shell : [knuckle x | x <- [-2 * segment, 0, 2 * segment]]))
        [barrel (hingeRadius + clearance) segment x | x <- [-segment, segment]]
        : cones 0
    )
  where
    rim = height - wall
    shell =
      translate (V3 0 (-depth / 2) (rim / 2)) (box (V3 width depth rim))
        <-> translate (V3 0 (-depth / 2) (wall + height / 2)) do
          box (V3 (width - 2 * wall) (depth - 2 * wall) height)
    -- Square at the back, for the lid to come to rest against.
    knuckle x =
      barrel hingeRadius segment x
        <||> translate (V3 x (-hingeRadius / 2) (height - hingeRadius / 2)) do
          box (V3 segment hingeRadius hingeRadius)

lid :: Form'
lid =
  difference
    (union ([plate, rim] <> concat [[barrel hingeRadius w x, web x] | x <- [-segment, segment]]))
    (cones clearance)
  where
    w = segment - 2 * clearance
    -- The back edge of the lid, which meets the corner of the box's knuckles
    -- when it is open by a right angle and 'past'.
    back = -(hingeRadius * (1 + cos past + sin past))
    -- Overhangs the front, to lift it by.
    front = -(depth + 2)
    plate =
      slab width (front, back) (height - wall, height)
    -- Fits inside the walls, to keep the lid in line.
    rim =
      let inset = wall + clearance
          inside = width - 2 * inset
          z = (height - 2 * wall, height - wall)
       in slab inside (inset - depth, back) z
            <-> slab (inside - 2 * wall) (inset - depth + wall, back - wall) z
    web x =
      translate (V3 x 0 0) do
        slab w (back - wall, -hingeRadius) (height - wall, height)

-- | A block centered across the box, between two values of y and of z.
slab :: Double -> (Double, Double) -> (Double, Double) -> Form'
slab w (y0, y1) (z0, z1) =
  translate (V3 0 ((y0 + y1) / 2) ((z0 + z1) / 2)) do
    box (V3 w (y1 - y0) (z1 - z0))

-- | Open the lid by an angle.
open :: Double -> Form' -> Form'
open a =
  translate hingeAxis . rotate (-a) (V3 1 0 0) . translate (negate <$> hingeAxis)

-- | Lay a model on its back.
backDown :: Form' -> Form'
backDown = rotate (-(pi / 2)) (V3 1 0 0)

-- | A radius in from both the back and the top, so that the top of the lid
-- comes level with the back of the box when it is open at a right angle.
hingeAxis :: V3 Double
hingeAxis = V3 0 (-hingeRadius) (height - hingeRadius)

hingeRadius :: Double
hingeRadius = 3

-- | The width of each of the five hinge knuckles.
segment :: Double
segment = width / 5

-- | A cylinder of radius @r@ and width @w@ on the hinge axis, centered at @x@.
barrel :: Double -> Double -> Double -> Form'
barrel r w x =
  translate (hingeAxis + V3 x 0 0) do
    rotate (pi / 2) (V3 0 1 0) (cylinder w r)

-- | The four cones the lid turns on, each pointing from a knuckle of the box
-- into one of the lid's. At 45 degrees they print without support. Cut the
-- sockets with @c@ of clearance, measured square to the slope.
cones :: Double -> [Form']
cones c =
  [ translate (hingeAxis + V3 (x - d * segment / 2) 0 0) do
      rotate (d * pi / 2) (V3 0 1 0) do
        translate (V3 0 0 ((len - root) / 2)) do
          cylinder2 (len + root) (base + root, base - len)
  | x <- [-segment, segment],
    d <- [-1, 1]
  ]
  where
    -- The cone starts inside its own knuckle, to join it solidly.
    root = 0.5
    tip = 0.3
    base = 2 + c * sqrt 2
    len = 2 - tip + c
