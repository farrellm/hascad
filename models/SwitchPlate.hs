{-# LANGUAGE BlockArguments #-}

-- | A cover for a toggle light switch, worked by a planetary gear train.
--
-- The knob turns the ring gear. The planets turn on posts that stand on the
-- plate, so they carry the motion to the sun, which goes the other way. A pin
-- on the sun swings a lever, and the eye of the lever moves the toggle. Pushing
-- the knob to the right turns the light on.
--
-- Modelled assembled and half way between on and off: the wall is the plane
-- z = 0, the front faces positive z, and y is up. The toggle is at the origin.
--
-- The gears are herringbones, which can't slide past each other along their
-- axes. So they have to print in mesh, and in return the planets, held by the
-- frame, hold the sun and the ring.
module SwitchPlate where

import Component.Gear
import Graphics.Scad

render :: IO ()
render = do
  writeScad "switch-plate.scad" plate1
  writeScad "switch-plate-gears.scad" gears1
  writeScad "switch-plate-frame.scad" frame1
  writeScad "switch-plate-lever.scad" lever1
  writeScad "switch-plate-assembled.scad" assembled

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

fine :: Form' -> Form'
fine = fa 3 . fs 0.3

-- * The switch

-- | What a wall plate for a toggle switch has to fit: the distance of its
-- screws from the middle, and the opening for the toggle.
screwY, openingWidth, openingHeight :: Double
screwY = 60.3 / 2
openingWidth = 10.3
openingHeight = 23.8

-- | The inside of the lever's eye. It is loose on the toggle, which snaps over
-- by itself once it is past the middle.
eye :: V2 Double
eye = V2 13 10

-- * Heights

-- | The front of the plate.
plateTop :: Double
plateTop = 5

-- | The gears stand on pads around the posts, clear of the plate.
gearBottom, gearHeight, gearTop :: Double
gearBottom = plateTop + 0.6
gearHeight = 8
gearTop = gearBottom + gearHeight

-- | The top of the posts, which the frame is screwed to. The planets are left a
-- little room below it.
postTop :: Double
postTop = gearTop + 0.4

leverBottom, leverTop :: Double
leverBottom = gearTop + 0.5
leverTop = leverBottom + 3

-- | The top of the two pins that go through the lever. They stand proud of it,
-- so that a washer on them doesn't clamp it.
pinTop :: Double
pinTop = leverTop + 0.3

-- * Across

-- | Between parts that move against each other.
clearance :: Double
clearance = 0.3

-- | How far the sun turns to either side.
throw :: Double
throw = 30 * pi / 180

involute :: Involute
involute = defaultInvolute 3

-- | 18 + 42 teeth divide by three, so that the planets are evenly spaced. The
-- shift on the planets is the least that avoids undercutting 12 teeth; the one
-- on the sun leaves more of it outside the slots.
train :: Planetary
train =
  Planetary
    { rOuter = 73.5,
      sunTeeth = 18,
      planetTeeth = 12,
      sunShift = 0.3,
      planetShift = 0.3,
      nPlanet = 3,
      backlash = clearance,
      height = gearHeight,
      helixAngle = Just (pi * 20 / 180)
    }

-- | Put a copy on the axis of each planet.
atPlanets :: Form' -> Form'
atPlanets m =
  union [rotate a (V3 0 0 1) (translate (V3 d 0 0) m) | a <- planetAngles train]
  where
    d = centerDistance involute train

postRadius :: Double
postRadius = 5

-- | Where the lever turns.
pivotX :: Double
pivotX = -50

-- | The circle that the sun's pin and the slots for its stops are on.
pinCircle :: Double
pinCircle = 19.6

-- | Of the pins through the lever and of the stops.
pinRadius :: Double
pinRadius = 2.5

-- | A hole for an M3 screw to cut its own thread in.
pilot :: Double
pilot = 1.25

-- * Parts

plate :: Form'
plate =
  color plateColor . realize $
    plateBase
      <> positive (translate (V3 pivotX 0 0) (tube (plateTop, pinTop) pinRadius))
      <> negative (atPlanets (tube (4, postTop + 1) pilot))
      <> negative (translate (V3 pivotX 0 0) (tube (6, pinTop + 1) pilot))

plateColor, gearColor, frameColor, leverColor :: Color
plateColor = "#5b5a33"
gearColor = "#e3c79b"
frameColor = "#5a3d24"
leverColor = "#4a3520"

-- | The plate, with the posts that the planets and the lever turn on, but not
-- what holds those on.
plateBase :: Part Form'
plateBase =
  positive (slab (0, plateTop) (rounded 4 (V2 133 133)))
    <> negative (slab (-1, 2) (rounded 2 (V2 40 110)))
    <> negative (slab (-1, plateTop + 1) (rectangle (V2 openingWidth openingHeight)))
    <> foldMap wallScrew [screwY, -screwY]
    <> negative (engrave (V2 27 38) "ON")
    <> negative (engrave (V2 27 (-38)) "OFF")
    <> positive (atPlanets (tube (plateTop - 0.01, gearBottom) 8))
    <> positive (atPlanets (tube (plateTop - 0.01, postTop) postRadius))
    <> positive (union (fmap (\y -> translate (V3 0 y 0) stop) [pinCircle, -pinCircle]))
    <> positive (translate (V3 pivotX 0 0) (tube (plateTop - 0.01, leverBottom) 7.5))
  where
    -- Through a slot in the sun, to stop it at either end of its throw.
    stop = tube (plateTop - 0.01, gearTop - 0.2) pinRadius

-- | For a countersunk 6-32 screw at a height on the plate, which goes into the
-- switch. The gears pass over its head.
wallScrew :: Double -> Part Form'
wallScrew y =
  negative . translate (V3 0 y 0) $
    tube (-1, plateTop + 1) 2
      <||> translate (V3 0 0 (plateTop - 2.3)) (cylinder2' 2.31 (2, 4))

-- | The gears and the knob on the ring.
gears :: Form'
gears =
  color gearColor . realize $
    gearsBase
      <> positive (translate (V3 pinCircle 0 0) (tube (gearTop - 0.01, pinTop) pinRadius))
      <> negative (translate (V3 pinCircle 0 0) (tube (gearBottom + 2, pinTop + 1) pilot))

-- | The gears, with the shoulder on the sun that the lever rests on, but not
-- the pin that goes through the lever.
gearsBase :: Part Form'
gearsBase =
  gearTrain
    <> negative (throughGears sunHoles)
    <> positive (translate (V3 pinCircle 0 0) (tube (gearTop - 0.01, leverBottom) 3.8))
  where
    sunHoles =
      union
        [ circle 15.1,
          slot (tau / 4) throw,
          slot (-(tau / 4)) throw,
          -- Only for show.
          slot (tau * 4 / 9) (5 * pi / 180),
          slot (tau * 5 / 9) (5 * pi / 180)
        ]
    slot = arc pinCircle (pinRadius + clearance)

-- | Through the gears, from below them to above.
throughGears :: Shape' -> Form'
throughGears = slab (gearBottom - 1, gearTop + 1)

-- | The gears with the knob on the ring and the bores of the planets, but none
-- of the holes in the sun.
gearTrain :: Part Form'
gearTrain =
  positive (translate (V3 0 0 (gearBottom + gearHeight / 2)) (planetary involute train))
    <> positive (gearSlab (union [rotate2d (fromIntegral k * tau / fromIntegral nRing) spike | k <- [0 .. nRing - 1]]))
    <> positive knob
    <> negative (atPlanets (throughGears (circle (postRadius + clearance))))
  where
    gearSlab = slab (gearBottom, gearTop)
    nRing = ringTeeth train
    -- Only for show.
    spike = convex [V2 72.5 (-4), V2 78.5 (-0.8), V2 78.5 0.8, V2 72.5 4]
    -- The ball is cut off flat where it would overhang by more than 45 degrees.
    knob =
      let r = 11
          y = 96
       in gearSlab (hull [at 0 73 (circle 8), at 0 y (circle 6)])
            <||> ( translate (V3 0 y (gearBottom + r / sqrt 2)) (sphere r)
                     <&&> translate (V3 0 y (gearBottom + r)) (cube (2 * r))
                 )

-- | Holds the planets on their posts, and the ring down.
frame :: Form'
frame = frameWith 1.7

frameThickness :: Double
frameThickness = 4

-- | The frame, with holes of a radius over the posts.
frameWith :: Double -> Form'
frameWith r =
  color frameColor $
    slab (postTop, postTop + frameThickness) outline
      <-> atPlanets (tube (postTop - 1, postTop + frameThickness + 1) r)
  where
    d = centerDistance involute train
    -- Growing the outline and shrinking it again rounds the inside corners.
    outline =
      offsetR (-6) False . offsetR 6 False $
        union (circle 74.5 <-> circle 66 : [rotate2d a arm | a <- planetAngles train])
    arm =
      at d 0 (circle 9.5)
        <||> at ((d + 70) / 2) 0 (rectangle (V2 (70 - d) 15))

-- | Reaches from its pivot, across the toggle, to the pin on the sun.
lever :: Form'
lever =
  color leverColor $
    slab (leverBottom, leverTop) outline
      -- Reaches down through the sun, as the toggle may not come up as far as
      -- the rest of the lever.
      <||> slab (plateTop + 1, leverBottom + 0.01) (rounded 6 ((+ 3.2) <$> eye))
      <-> slab (plateTop, leverTop + 1) (rounded 4.4 eye)
      <-> slab (leverBottom - 1, leverTop + 1) (at pivotX 0 (circle hole) <||> pinSlot)
  where
    hole = pinRadius + clearance
    outline =
      offsetR (-2) False . offsetR 2 False $
        union
          [ at pivotX 0 (circle 7),
            at (pivotX / 2) 0 (rectangle (V2 (-pivotX) 8)),
            rounded 9 (V2 30 19),
            hull [circle 6.5, at pinCircle 0 (circle 6.5)],
            arrow,
            mirror (V2 0 1) arrow
          ]
    arrow =
      at 22 9 (rectangle (V2 2.4 14))
        <||> convex [V2 18 15, V2 26 15, V2 22 23]
    -- The pin comes closer to the pivot as the sun turns.
    pinSlot =
      let near = sqrt ((pinCircle * cos throw - pivotX) ** 2 + (pinCircle * sin throw) ** 2)
       in hull [at (pivotX + near - 0.2) 0 (circle hole), at (pinCircle + 0.2) 0 (circle hole)]

-- * Drawing

-- | An outline drawn out between two heights.
slab :: (Double, Double) -> Shape' -> Form'
slab (z0, z1) = translate (V3 0 0 z0) . linearExtrude (z1 - z0) False 10 0

tube :: (Double, Double) -> Double -> Form'
tube z r = slab z (circle r)

at :: Double -> Double -> Shape' -> Shape'
at x y = translate (V2 x y)

-- | A rectangle with its corners rounded to a radius.
rounded :: Double -> V2 Double -> Shape'
rounded r (V2 w h) =
  hull [at x y (circle r) | x <- [r - w / 2, w / 2 - r], y <- [r - h / 2, h / 2 - r]]

-- | What a circle of radius @w@ sweeps going round the origin at a distance,
-- by an angle to either side of a middle one.
arc :: Double -> Double -> Double -> Double -> Shape'
arc r w middle half = union (zipWith (\a b -> hull [a, b]) dots (drop 1 dots))
  where
    n = 12 :: Int
    dots =
      [ rotate2d (middle + half * (2 * fromIntegral k / fromIntegral n - 1)) (at r 0 (circle w))
      | k <- [0 .. n]
      ]

-- | Cut a word into the plate, centered on a point.
engrave :: V2 Double -> String -> Form'
engrave (V2 x y) word =
  slab (plateTop - 0.8, plateTop + 1) . at x y $
    union [at ((fromIntegral k - middle) * 9.5) 0 (letter c) | (k, c) <- zip [0 :: Int ..] word]
  where
    middle = fromIntegral (length word - 1) / 2

-- | The letters of ON and OFF, 10 mm tall.
letter :: Char -> Shape'
letter = \case
  'O' -> scale (V2 0.75 1) (circle 5) <-> scale (V2 0.6 1) (circle 3.6)
  'N' -> union [bar (V2 (-2.8) (-4.3)) (V2 (-2.8) 4.3), bar (V2 (-2.8) 4.3) (V2 2.8 (-4.3)), bar (V2 2.8 (-4.3)) (V2 2.8 4.3)]
  'F' -> union [bar (V2 (-2.5) (-4.3)) (V2 (-2.5) 4.3), bar (V2 (-2.5) 4.3) (V2 2.8 4.3), bar (V2 (-2.5) 0.3) (V2 1.8 0.3)]
  _ -> union []
  where
    bar (V2 x0 y0) (V2 x1 y1) = hull [at x0 y0 (circle 0.7), at x1 y1 (circle 0.7)]
