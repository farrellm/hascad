{-# LANGUAGE NoFieldSelectors #-}

-- | A pin split in two along its length, with a barb on the end. It goes up
-- through a hole in another part and snaps over the top of it, to hold the
-- part on without a screw. The part can still turn on the pin.
--
-- The pin stands along z, rooted at z = 0 at the bottom of a bore in its own
-- body. The prongs have to bend from that bore to let the barb through, so the
-- bore makes them longer than the parts they hold are thick. The slot between
-- the prongs runs along x, so they bend towards each other along y.
--
-- > realize (positive post <> snapPin p)
--
-- Prongs printed standing up bend across their layers. PLA takes it at the
-- lengths 'snapPin' is meant for, about ten times the pin's radius; PETG has
-- more margin.
module Component.SnapPin
  ( SnapPin (..),
    snapPin,
    hole,
    barbTop,
  )
where

import Graphics.Scad

data SnapPin = SnapPin
  { radius :: Double,
    -- | Around the pin, in its bore and in the hole of what it holds, and
    -- between the barb and the top of what it holds.
    clearance :: Double,
    -- | The height above the root of the underside of what the pin holds.
    seat :: Double,
    -- | The thickness of what the pin holds.
    grip :: Double
  }

-- | How far the barb stands out from the pin.
lip :: Double
lip = 0.75

-- | The radius of the hole for the pin, in the part it holds.
hole :: SnapPin -> Double
hole p = p.radius + p.clearance

-- | The height of the top of the pin, above its root.
barbTop :: SnapPin -> Double
barbTop p = barb p + lip + lead

-- | The underside of the barb.
barb :: SnapPin -> Double
barb p = p.seat + p.grip + p.clearance

-- | The cone on the end of the pin, which pushes the prongs together.
lead :: Double
lead = 2

-- | The bore to cut in the body the pin stands on, and the pin.
snapPin :: SnapPin -> Part Form'
snapPin p =
  negative (cylinder' (p.seat + 0.01) (hole p))
    <> positive (prongs <-> slot)
  where
    r = p.radius
    prongs =
      union
        [ translate (V3 0 0 (-0.01)) (cylinder' (barb p + 0.01) r),
          -- 45 degrees underneath, to print.
          translate (V3 0 0 (barb p)) (cylinder2' lip (r, r + lip)),
          translate (V3 0 0 (barb p + lip)) (cylinder2' lead (r + lip, r - 0.4))
        ]
    -- Wide enough for the barb to go through the hole when the prongs touch,
    -- with a little to spare.
    w = 2 * (lip - p.clearance) + 0.3
    slot =
      translate (V3 0 0 (barbTop p / 2 + 0.5)) $
        box (V3 (2 * (r + lip) + 1) w (barbTop p + 1))
