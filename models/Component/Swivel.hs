{-# LANGUAGE NoFieldSelectors #-}

-- | A print-in-place joint that turns all the way round, carried over from the
-- snake puzzle.
--
-- A plug on one body widens at 45 degrees inside a socket in the other, so that
-- it can turn but not pull out.  The joint is drawn about the y axis: the body
-- with the 'socket' lies behind y = 0, which is its face, and the one with the
-- 'plug' starts 'clearance' in front of it.
--
-- > realize (positive back <> socket s) <||> spin a (realize (positive front <> plug s))
--
-- It is meant to print unturned and lying down, with z up.
module Component.Swivel
  ( Swivel (..),
    socket,
    plug,
    spin,
  )
where

import Graphics.Scad

data Swivel = Swivel
  { -- | The radius of the plug where it leaves its body, and is thinnest.
    neck :: Double,
    -- | The radius of the plug at its widest.  It goes into the socket as far
    -- as it widens, and the socket is larger by the clearance all round.
    radius :: Double,
    -- | Between the plug and the socket, and between the faces of the bodies.
    clearance :: Double
  }

-- | The hole to add to the body behind the joint.
socket :: Swivel -> Part Form'
socket s =
  negative . backward $
    translate (V3 0 0 (-over)) (cylinder2' (d + over) (r - over, r + d))
      <&&> cylinder (3 * d) (s.radius + c)
  where
    c = s.clearance
    d = s.radius - s.neck + c
    -- Measured square to the slope.
    r = s.neck + c * sqrt 2
    -- Cuts a little past the face.
    over = 0.01

-- | The plug to add to the body in front of the joint.
--
-- Its underside is cut to slope up at 45 degrees from the bottom of the neck.
-- The rim of a whole cone would hang below the neck, and start in the air when
-- it prints.
plug :: Swivel -> Part Form'
plug s =
  positive . backward $
    cylinder2' d (s.neck, s.radius)
      <||> translate (V3 0 0 (-(s.clearance + root))) (cylinder' (s.clearance + root + 0.01) s.neck)
      <&&> supported
  where
    d = s.radius - s.neck
    -- The neck starts inside its own body, to join it solidly.
    root = 0.5
    -- A cube standing on a corner just under the neck, at the face of its body.
    -- One face slopes up into the socket, and an edge slopes up the other way.
    size = 4 * s.radius
    supported =
      translate (V3 0 (-(s.neck + s.clearance)) (-s.clearance))
        . rotate (-(pi / 4)) (V3 1 0 0)
        . translate (V3 0 (size / 2) 0)
        . rotate (-(pi / 4)) (V3 0 1 0)
        . translate (V3 (size / 2) 0 (size / 2))
        $ cube size

-- | Turn the body in front by an angle.
spin :: Double -> Form' -> Form'
spin a = rotate a (V3 0 1 0)

-- | Point a model that stands along z towards negative y, with its y up.
backward :: Form' -> Form'
backward = rotate (pi / 2) (V3 1 0 0)
