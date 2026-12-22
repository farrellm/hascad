{-# LANGUAGE NoFieldSelectors #-}

-- | A print-in-place hinge that folds from straight to a right angle, carried
-- over from the snake puzzle.
--
-- A tongue on one body turns on cones between the cheeks of a fork in the
-- other.  Unlike "Component.Hinge", which runs along an edge, this sits in the
-- middle of two bars joined end to end, and stops at both ends of its travel.
--
-- The joint turns about the x axis.  The body with the 'fork' ends 'radius' in
-- front of the axis, at y = 'radius', and the one with the 'tongue' starts
-- 'clearance' further on.  Both reach 'radius' above and below the axis.
--
-- > realize (positive back <> fork j) <||> bend a (realize (positive front <> tongue j))
--
-- It is meant to print straight, with z up, and then nothing needs support.
module Component.Clevis
  ( Clevis (..),
    fork,
    tongue,
    bend,
  )
where

import Graphics.Scad

data Clevis = Clevis
  { -- | The width of the bodies, along the axis.
    width :: Double,
    -- | Half the thickness of the bodies.
    radius :: Double,
    -- | The width of the tongue.  The cheeks on either side have to be thicker
    -- than 'cone'.
    thickness :: Double,
    -- | The radius of the cones, and of the end of the tongue that they are on.
    cone :: Double,
    -- | Between the tongue and the fork, and between the bodies.
    clearance :: Double
  }

-- | The cuts that make a fork of the body behind the joint: room above for the
-- other body to fold into, the slot for the tongue, and the sockets.
--
-- The slot comes out at the top @radius + sqrt 2 * (cone + clearance)@ behind the
-- axis, so the body should reach further back than that.
fork :: Clevis -> Part Form'
fork j = negative $ union [room, slot, pivot j c]
  where
    c = j.clearance
    r = j.radius
    room =
      translate (V3 0 r r) (box (V3 (j.width + 2) (2 * r) (2 * r)))
        <-> sideways (cylinder (j.width + 4) r)
    -- Its floor slopes at 45 degrees, to meet the tongue at both ends of the
    -- travel.
    slot =
      rotate (-(pi / 4)) (V3 1 0 0)
        . translate (V3 0 0 (2 * r - j.cone - c))
        $ box (V3 (j.thickness + 2 * c) (6 * r) (4 * r))

-- | The tongue and its cones, to add to the body in front of the joint.
tongue :: Clevis -> Part Form'
tongue j =
  positive $
    pivot j 0 <||> hull (disc 0 0 : [disc y z | y <- [near, far], z <- [-near, near]])
  where
    disc y z = translate (V3 0 y z) (sideways (cylinder j.thickness j.cone))
    near = j.radius - j.cone
    -- Ends inside its own body, to join it solidly.
    far = j.radius + j.clearance + 0.5

-- | Fold the body in front up by an angle, from 0 when the two are in line to a
-- right angle.
bend :: Double -> Form' -> Form'
bend a = rotate a (V3 1 0 0)

-- | The end of the tongue with a cone on each side, larger all round by a
-- clearance measured square to the slope.
pivot :: Clevis -> Double -> Form'
pivot j c =
  hull
    [ sideways (cylinder j.thickness base),
      sideways (cylinder (j.thickness + 2 * len) (base - len))
    ]
  where
    tip = 0.3
    base = j.cone + c * sqrt 2
    len = j.cone - tip + c

-- | Lay a model that stands along z on the x axis.
sideways :: Form' -> Form'
sideways = rotate (pi / 2) (V3 0 1 0)
