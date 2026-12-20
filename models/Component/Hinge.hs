{-# LANGUAGE NoFieldSelectors #-}

-- | A print-in-place hinge of five knuckles, turning on cones.
--
-- The first, middle and last knuckles belong to the part that stays still, and
-- the two between them to the part that moves.  The still part carries 'cones'
-- with no clearance, and the moving part has them cut out of it with some.
module Component.Hinge
  ( Hinge (..),
    still,
    moving,
    barrel,
    cones,
    turn,
  )
where

import Graphics.Scad

data Hinge = Hinge
  { -- | The middle of the axis.
    axis :: V3 Double,
    -- | The direction of the axis, a unit vector at right angles to z.
    along :: V3 Double,
    -- | The radius of the knuckles.
    radius :: Double,
    -- | The radius of the cones where they leave their knuckles.
    cone :: Double,
    -- | The width of each knuckle.
    segment :: Double
  }

-- | Where along the axis the knuckles of the still part are centered.
still :: Hinge -> [Double]
still h = [-(2 * h.segment), 0, 2 * h.segment]

-- | Where along the axis the knuckles of the moving part are centered.
moving :: Hinge -> [Double]
moving h = [-h.segment, h.segment]

-- | A cylinder of radius @r@ and width @w@ on the axis, centered @d@ along it.
barrel :: Hinge -> Double -> Double -> Double -> Form'
barrel h r w d = onAxis h d (cylinder w r)

-- | The four cones the hinge turns on, each pointing from a knuckle of the
-- still part into one of the moving part's.  At 45 degrees they print without
-- support, where a pin would have to bridge.  Cut the sockets with @c@ of
-- clearance, measured square to the slope.
cones :: Hinge -> Double -> [Form']
cones h c =
  [ onAxis h (d + s * (len - root - h.segment) / 2) $
      cylinder2 (len + root) (if s > 0 then (foot, point) else (point, foot))
  | d <- moving h,
    s <- [-1, 1]
  ]
  where
    -- The cone starts inside its own knuckle, to join it solidly.
    root = 0.5
    tip = 0.3
    base = h.cone + c * sqrt 2
    len = h.cone - tip + c
    foot = base + root
    point = base - len

-- | Turn a model about the axis by an angle.
turn :: Hinge -> Double -> Form' -> Form'
turn h a = translate h.axis . rotate a h.along . translate (negate <$> h.axis)

-- | Lay a model that stands along z on the axis, @d@ along it.
onAxis :: Hinge -> Double -> Form' -> Form'
onAxis h d =
  translate (h.axis + fmap (* d) h.along) . rotate (pi / 2) (V3 (-y) x 0)
  where
    V3 x y _ = h.along
