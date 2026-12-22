{-# LANGUAGE BlockArguments #-}

-- | A box with two drawers under a shallow tray, and a lid over the tray on a
-- print-in-place hinge along its back.
--
-- Modelled closed and upright: x runs across, the back is the plane y = 0 with
-- the box in front of it, towards negative y, and it stands on z = 0.
module JewelryBox where

import Component.Hinge
import Graphics.Scad

render :: IO ()
render = do
  writeScad "jewelry-box.scad" box1
  writeScad "jewelry-box-drawer.scad" drawer1

-- | The box lying on its back with the lid open at a right angle, flat on the
-- bed beside it: the pose to print in.
box1 :: Form'
box1 = fa 3 . fs 0.3 $ backDown (body <||> open (pi / 2) lid)

-- | One of the two drawers, which are alike, standing on its bottom to print.
drawer1 :: Form'
drawer1 = fa 3 . fs 0.3 $ drawer

-- | Outside dimensions with the lid closed, not counting its finger lip or the
-- pulls of the drawers.
width, depth, height :: Double
width = 80
depth = 50
height = rim + wall

-- | The inside heights of the tray and of the opening for each drawer.
trayHeight, drawerHeight :: Double
trayHeight = 10
drawerHeight = 15

-- | The top of the walls, which the lid rests on.
rim :: Double
rim = trayFloor + trayHeight

trayFloor :: Double
trayFloor = wall + 2 * (drawerHeight + wall)

-- | The floors that the drawers stand on.
drawerFloors :: [Double]
drawerFloors = [wall, 2 * wall + drawerHeight]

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
    shell =
      difference
        (slab width (-depth, 0) (0, rim))
        (tray : [slab inside (-(depth + 1), -wall) (z, z + drawerHeight) | z <- drawerFloors])
    inside = width - 2 * wall
    -- The front slopes at 45 degrees, as it would otherwise be a ceiling with
    -- nothing under it when the box prints on its back.
    tray =
      let front = wall - depth
       in across
            inside
            [ V2 (-wall) trayFloor,
              V2 (-wall) (rim + 1),
              V2 (front - 1) (rim + 1),
              V2 (front + trayHeight) trayFloor
            ]
    -- Square at the back, for the lid to come to rest against.
    knuckle x =
      barrel hinge r hinge.segment x
        <||> translate (V3 x (-r / 2) (height - r / 2)) do
          box (V3 hinge.segment r r)

lid :: Form'
lid =
  difference
    (union ([plate, lip] <> concat [[barrel hinge r w x, web x] | x <- moving hinge]))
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
    -- Fits inside the walls, to keep the lid in line, and stops short of the
    -- slope at the front of the tray.
    lip =
      let w' = width - 2 * (wall + clearance)
          y = 2 * wall + clearance * sqrt 2 - depth
          z = (height - 2 * wall, height - wall)
       in slab w' (y, back) z
            <-> slab (w' - 2 * wall) (y + wall, back - wall) z
    web x =
      translate (V3 x 0 0) do
        slab w (back - wall, -r) (height - wall, height)

-- | A drawer, standing on z = 0 with its back at y = 0. It is as deep as its
-- opening, so that it is flush with the front when it is pushed home.
drawer :: Form'
drawer =
  slab w (front, 0) (0, h)
    <-> slab (w - 2 * wall) (front + wall, -wall) (wall, h + 1)
    <||> pull
  where
    w = width - 2 * (wall + clearance)
    h = drawerHeight - 2 * clearance
    front = wall - depth
    -- Slopes out at 45 degrees, to print without support.
    pull =
      let top = h - 3
          out = 5
          bottom = top - out - 2
       in across
            (width / 4)
            [ V2 (front + wall / 2) bottom,
              V2 front bottom,
              V2 (front - out) (bottom + out),
              V2 (front - out) top,
              V2 (front + wall / 2) top
            ]
            <-> groove top
    -- Along the top of the pull, for a fingertip to catch on: 1.5 mm deep, with
    -- a ridge of 1 mm left in front of it.
    groove top =
      translate (V3 0 (front - 2.2) (top + 0.3)) do
        rotate (pi / 2) (V3 0 1 0) do
          cylinder (width / 4 + 2) 1.8

-- | A convex outline in y and z, drawn out to a width centered across the box.
across :: Double -> [V2 Double] -> Form'
across w =
  rotate' (V3 (pi / 2) 0 (pi / 2)) . linearExtrude w True 2 0 . convex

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
