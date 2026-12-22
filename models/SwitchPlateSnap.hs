-- | 'SwitchPlate' put together without screws, other than the two that hold
-- any cover to its switch. The frame and the lever snap onto pins with barbs
-- on their ends, where the other model has screws.
--
-- Modelled as 'SwitchPlate' is, and from its parts. The lever is the same.
--
-- To take it apart, squeeze the prongs of a pin together, and lift the part
-- over the barb.
module SwitchPlateSnap where

import Component.SnapPin
import Graphics.Scad
import SwitchPlate
  ( atPlanets,
    clearance,
    fine,
    frameThickness,
    frameWith,
    gearBottom,
    gearColor,
    gearsBase,
    lever,
    leverBottom,
    leverTop,
    pinCircle,
    pinRadius,
    pivotX,
    plateBase,
    plateColor,
    plateTop,
    postTop,
  )

render :: IO ()
render = do
  writeScad "switch-plate-snap.scad" plate1
  writeScad "switch-plate-snap-gears.scad" gears1
  writeScad "switch-plate-snap-frame.scad" frame1
  writeScad "switch-plate-snap-lever.scad" lever1
  writeScad "switch-plate-snap-assembled.scad" assembled

-- | The plate, on its back. The recess for the switch needs support.
plate1 :: Form'
plate1 = fine plate

-- | The ring, the sun and the planets, in mesh.
gears1 :: Form'
gears1 = fine $ translate (V3 0 0 (-gearBottom)) gears

-- | The frame, on its back.
frame1 :: Form'
frame1 = fine $ translate (V3 0 0 (-postTop)) frame

-- | The lever on its face, so that the collar around the eye points up.
lever1 :: Form'
lever1 = fine . rotate pi (V3 1 0 0) $ translate (V3 0 0 (-leverTop)) lever

-- | Everything in place, to look at.
assembled :: Form'
assembled = fine $ union [plate, gears, frame, lever]

-- | Pins on the plate are rooted this far down their posts, and the one on the
-- sun this far down the sun, to make the prongs long enough to bend.
plateRoot, sunRoot :: Double
plateRoot = plateTop + 1
sunRoot = gearBottom + 2

-- | A pin rooted at a height, holding a part between two others.
pinAt :: Double -> (Double, Double) -> SnapPin
pinAt root (bottom, top) =
  SnapPin
    { radius = pinRadius,
      clearance = clearance,
      seat = bottom - root,
      grip = top - bottom
    }

-- | Through the frame, from each planet's post.
framePin :: SnapPin
framePin = pinAt plateRoot (postTop, postTop + frameThickness)

-- | Through the lever, where it turns.
pivotPin :: SnapPin
pivotPin = pinAt plateRoot (leverBottom, leverTop)

-- | Through the slot in the lever, from the sun. Its slot runs along x, so the
-- prongs bend across the slot in the lever rather than along it.
sunPin :: SnapPin
sunPin = pinAt sunRoot (leverBottom, leverTop)

plate :: Form'
plate =
  color plateColor . realize $
    plateBase
      <> atPlanets' (up plateRoot (snapPin framePin))
      <> fmap (translate (V3 pivotX 0 0)) (up plateRoot (snapPin pivotPin))
  where
    atPlanets' = fmap atPlanets

gears :: Form'
gears =
  color gearColor . realize $
    gearsBase <> fmap (translate (V3 pinCircle 0 0)) (up sunRoot (snapPin sunPin))

frame :: Form'
frame = frameWith (hole framePin)

up :: Double -> Part Form' -> Part Form'
up z = fmap (translate (V3 0 0 z))
