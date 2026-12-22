-- | 'SwitchPlateSnap' for a rocker switch instead of a toggle: one of the wide
-- ones that fill a 33 by 67 mm opening, and turn on when the top half is
-- pressed in.
--
-- A rocker has to be pressed in, not pushed across, so this has no lever. Two
-- plungers slide through a deck over the rocker, one onto each half of it, and
-- channels in the underside of the sun push them down. Each channel is level
-- for half of the sun's throw and slopes down over the other, so that turning
-- the knob to the right presses the top half in and to the left the bottom.
-- When one half goes in the other comes out, and pushes its plunger back up
-- into its channel.
--
-- The rocker sticks out further than a toggle's plate is thick, and the sun
-- covers it, so the gears stand on the deck, higher than in 'SwitchPlate'.
-- Otherwise they are the same, as is the frame, which snaps on as in
-- 'SwitchPlateSnap'.
--
-- Modelled as 'SwitchPlate' is, and with the switch off: the bottom of the
-- rocker in, and the top out.
module SwitchPlateRocker where

import Component.SnapPin
import Graphics.Scad
import SwitchPlate
  ( atPlanets,
    clearance,
    engrave,
    fine,
    frameThickness,
    frameWith,
    gearBottom,
    gearColor,
    gearHeight,
    gearTrain,
    pinCircle,
    pinRadius,
    plateColor,
    plateTop,
    postRadius,
    postTop,
    rounded,
    slab,
    throw,
    tube,
    wallScrew,
  )
import SwitchPlate qualified as Toggle

render :: IO ()
render = do
  writeScad "switch-plate-rocker.scad" plate1
  writeScad "switch-plate-rocker-gears.scad" gears1
  writeScad "switch-plate-rocker-frame.scad" frame1
  writeScad "switch-plate-rocker-plungers.scad" plungers1
  writeScad "switch-plate-rocker-assembled.scad" assembled

-- | The plate, on its back. The recess for the switch and the space under the
-- deck need support.
plate1 :: Form'
plate1 = fine plate

-- | The ring, the sun and the planets, in mesh.
gears1 :: Form'
gears1 = fine $ translate (V3 0 0 (-gearBottom')) gears

-- | The frame, on its back.
frame1 :: Form'
frame1 = fine $ translate (V3 0 0 (-postTop')) frame

-- | Both plungers, standing up.
plungers1 :: Form'
plungers1 = fine $ union [translate (V3 x 0 0) plunger | x <- [-5, 5]]

-- | Everything in place, with a stand-in for the rocker, to look at.
assembled :: Form'
assembled =
  fine $
    union
      [ plate,
        gears,
        frame,
        translate (V3 0 plungerY (rockerUp + 0)) plunger,
        translate (V3 0 (-plungerY) (rockerUp - rockerTravel)) plunger,
        rocker
      ]

-- * The switch

-- | What a wall plate for a rocker switch has to fit: the distance of its
-- screws from the middle, and the opening for the rocker and the frame around
-- it, with a little room.
screwY :: Double
screwY = 96.8 / 2

opening :: V2 Double
opening = V2 33.6 67.1

-- | Measured from the wall: the highest that any part of the rocker comes,
-- and the height of its face under a plunger when that half is out.
--
-- These are guesses, and the whole design depends on them. Measure them with
-- the old cover off and the rocker either way, and change them before
-- printing. The face is measured 'plungerY' from the middle of the rocker.
rockerTop, rockerUp :: Double
rockerTop = 10
rockerUp = 9

-- | How far the face of the rocker moves under a plunger, from out to in.
-- Also a guess.
rockerTravel :: Double
rockerTravel = 2.5

-- | The plungers are as far above and below the middle as the stops are from
-- it, where the sun has room for a channel.
plungerY :: Double
plungerY = pinCircle

-- * Heights

-- | The deck over the rocker, which the plungers slide through.
deckBottom, deckTop :: Double
deckBottom = rockerTop + 0.5
deckTop = deckBottom + 4

-- | How much higher than in 'SwitchPlate' the gears are, so as to stand on the
-- deck.
raise :: Double
raise = deckTop + 0.6 - gearBottom

gearBottom', gearTop', postTop' :: Double
gearBottom' = gearBottom + raise
gearTop' = gearBottom' + gearHeight
postTop' = postTop + raise

-- | How deep the channels are where a plunger is let up. Deeper than
-- 'rockerTravel', so that a plunger always reaches into its channel.
channelDepth :: Double
channelDepth = rockerTravel + 1

-- * Parts

plate :: Form'
plate =
  color plateColor . realize $
    positive (slab (0, plateTop) (rounded 4 (V2 133 133)))
      <> positive (slab (plateTop - 0.01, deckTop) (rounded 4 ((+ 6) <$> opening)))
      <> negative (slab (-1, 2) (rounded 2 (V2 40 110)))
      <> negative (slab (-1, deckBottom) (rounded 1 opening))
      <> foldMap wallScrew [screwY, -screwY]
      <> negative (engrave (V2 33 38) "ON")
      <> negative (engrave (V2 33 (-38)) "OFF")
      <> negative (union [tube (deckBottom - 1, deckTop + 1) (pinRadius + clearance) & at' 0 y | y <- [plungerY, -plungerY]])
      <> positive (atPlanets (tube (plateTop - 0.01, gearBottom') 8))
      <> positive (atPlanets (tube (gearBottom' - 0.01, postTop') postRadius))
      -- Through slots in the sun, to stop it at either end of its throw.
      <> positive (union [tube (deckTop - 0.01, gearTop' - 0.2) pinRadius & at' x 0 | x <- [pinCircle, -pinCircle]])
      <> fmap atPlanets (fmap (translate (V3 0 0 gearBottom')) (snapPin framePin))
  where
    at' x y = translate (V3 x y 0)

-- | Through the frame, from each planet's post.
framePin :: SnapPin
framePin =
  SnapPin
    { radius = pinRadius,
      clearance = clearance,
      seat = postTop' - gearBottom',
      grip = frameThickness
    }

gears :: Form'
gears =
  color gearColor . realize $
    fmap (translate (V3 0 0 raise)) gearTrain
      <> negative (slab (gearBottom' - 1, gearTop' + 1) sunHoles)
      <> negative channel
      <> negative (mirror (V3 0 1 0) channel)
  where
    sunHoles =
      union
        [ circle 12,
          Toggle.arc pinCircle (pinRadius + clearance) 0 throw,
          Toggle.arc pinCircle (pinRadius + clearance) pi throw
        ]

-- | The channel in the underside of the sun for the top plunger, which the
-- plunger sits under at a quarter turn when the sun is in the middle of its
-- throw.
--
-- Turning the sun anticlockwise by @a@ puts the plunger under the quarter turn
-- less @a@. That half of the channel slopes down by 'rockerTravel' over most of
-- the throw, and is level for the rest of it; the other half is level at
-- 'channelDepth', which lets the plunger up as far as the rocker can push it.
--
-- The sloped ceiling prints as a short bridge, a plunger wide.
channel :: Form'
channel =
  union
    ( zipWith (\p q -> hull [p, q]) slices' (drop 1 slices')
        <> [end (tau / 4 - reach), end (tau / 4 + reach)]
    )
  where
    ramp = 25 * pi / 180
    -- Past the ends of the throw, with a little to spare.
    reach = throw + 8 * pi / 180
    n = 48 :: Int
    angles = [tau / 4 + reach * (2 * fromIntegral k / fromIntegral n - 1) | k <- [0 .. n]]
    depth a
      | a >= tau / 4 = channelDepth
      | otherwise = channelDepth - rockerTravel * min 1 ((tau / 4 - a) / ramp)
    w = pinRadius + clearance
    up' a = translate (V3 0 0 (gearBottom' - 1)) . rotate a (V3 0 0 1)
    -- Thin, so that the ceiling between two of them follows the slope along
    -- the plunger's path. Discs as wide as the channel would put each step at
    -- the height of the higher of the two.
    slices' =
      [ up' a (translate (V3 (pinCircle - w) (-0.005) 0) (box' (V3 (2 * w) 0.01 (1 + depth a))))
      | a <- angles
      ]
    end a = up' a (translate (V3 pinCircle 0 0) (cylinder' (1 + depth a) w))

frame :: Form'
frame = translate (V3 0 0 raise) (frameWith (hole framePin))

-- | Slides through the deck from the face of the rocker to its channel in the
-- sun. It stands on z = 0, and is long enough to reach the top of its channel
-- from the rocker when the rocker is out.
--
-- The top is round, to ride up the slope of the channel. The bottom is
-- chamfered, to print.
plunger :: Form'
plunger =
  color plateColor $
    union
      [ cylinder2' c (r - c, r),
        translate (V3 0 0 (c - 0.01)) (cylinder' (len - r - c + 0.02) r),
        translate (V3 0 0 (len - r)) (sphere r)
      ]
  where
    r = pinRadius
    c = 0.6
    len = gearBottom' + channelDepth - rockerUp

-- | A stand-in for the rocker, with its top half out.
rocker :: Form'
rocker =
  color "white"
    $ translate (V3 0 0 (rockerUp - rockerTravel / 2))
      . rotate (atan (rockerTravel / (2 * plungerY))) (V3 1 0 0)
    $ translate (V3 0 0 (-1.5)) (box (V3 27.8 61.4 3))
