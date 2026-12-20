{-# LANGUAGE BlockArguments #-}

-- | A box with a lid on a print-in-place hinge along its back.
--
-- Modelled closed and upright: x runs across, the back is the plane y = 0 with
-- the box in front of it, towards negative y, and it stands on z = 0.
module JewelryBox where

import Component.Hinge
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
        (union (shell : [knuckle x | x <- still hinge]))
        [barrel hinge (r + clearance) hinge.segment x | x <- moving hinge]
        : cones hinge 0
    )
  where
    r = hinge.radius
    rim = height - wall
    shell =
      translate (V3 0 (-depth / 2) (rim / 2)) (box (V3 width depth rim))
        <-> translate (V3 0 (-depth / 2) (wall + height / 2)) do
          box (V3 (width - 2 * wall) (depth - 2 * wall) height)
    -- Square at the back, for the lid to come to rest against.
    knuckle x =
      barrel hinge r hinge.segment x
        <||> translate (V3 x (-r / 2) (height - r / 2)) do
          box (V3 hinge.segment r r)

lid :: Form'
lid =
  difference
    (union ([plate, rim] <> concat [[barrel hinge r w x, web x] | x <- moving hinge]))
    (cones hinge clearance)
  where
    r = hinge.radius
    w = hinge.segment - 2 * clearance
    -- The back edge of the lid, which meets the corner of the box's knuckles
    -- when it is open by a right angle and 'past'.
    back = -(r * (1 + cos past + sin past))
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
        slab w (back - wall, -r) (height - wall, height)

-- | A block centered across the box, between two values of y and of z.
slab :: Double -> (Double, Double) -> (Double, Double) -> Form'
slab w (y0, y1) (z0, z1) =
  translate (V3 0 ((y0 + y1) / 2) ((z0 + z1) / 2)) do
    box (V3 w (y1 - y0) (z1 - z0))

-- | Open the lid by an angle.
open :: Double -> Form' -> Form'
open a = turn hinge (-a)

-- | Lay a model on its back.
backDown :: Form' -> Form'
backDown = rotate (-(pi / 2)) (V3 1 0 0)

-- | The hinge along the back. Its axis is a radius in from both the back and
-- the top, so that the top of the lid comes level with the back of the box
-- when it is open at a right angle.
hinge :: Hinge
hinge =
  Hinge
    { axis = V3 0 (-r) (height - r),
      along = V3 1 0 0,
      radius = r,
      cone = 2,
      segment = width / 5
    }
  where
    r = 3
