-- | A linear gear, or rack: a straight bar of teeth that a gear from
-- "Component.Gear" rolls along, turning its rotation into travel.
--
-- The rack runs along y, centered on the origin, with its pitch line on x = 0
-- and its teeth pointing to positive x.  Its height is along z, and it is
-- mirrored in z = 0 as 'herringbone' is, so a gear of the same height meshes
-- with it at the same z.
--
-- > let i = shifted 0.3 (defaultInvolute 2)
-- >     r = Rack {rackTeeth = 20, rackDepth = 6, rackHeight = 10, rackHelix = pi / 6, rackBacklash = 0.3}
-- >     pinion = herringbone r.rackHeight r.rackHelix (pitchRadius i 12) (gear i 12)
-- >  in rack i r <||> onRack i r 12 0 pinion
--
-- Give the rack the gear's own 'Involute' and helix angle; it takes the
-- opposite hand by itself.  A helix of zero makes a straight rack, for a gear
-- drawn with a plain extrusion.
--
-- A rack is a gear of infinite radius, and some things are simpler for that.
-- The flanks are flat.  A profile shift on the gear only moves its axis away
-- from the rack, by the whole of the shift: the working angle doesn't change
-- and no tip needs shortening.  So the rack itself has no use for a shift, and
-- ignores it.  The gear does: 'gear' doesn't cut away the flank where a rack
-- would, so with less than its 'minShift' the tips of the rack eat into the
-- backlash.  With too much, its own teeth come to a point and foul the rack;
-- keep its 'tipThickness' positive, by lowering the 'addendum' if need be.
--
-- The backlash is cut out of the rack alone, so the gear should have none of
-- its own.  The planets of a 'Planetary' already do, and their helix is the
-- opposite of the one it names.
--
-- Print it as it is drawn, standing on one side, so that the teeth overhang by
-- no more than the helix angle.
module Component.Rack
  ( Rack (..),
    rack,
    onRack,
    rackPitch,
    rackLength,
    rackDistance,
    rackTipThickness,
  )
where

import Component.Gear
import Graphics.Scad

data Rack = Rack
  { -- | How many teeth long it is.  The ends fall between teeth, so racks laid
    -- end to end carry on the pattern.  With a helix, the ends cut through the
    -- teeth that slant across them.
    rackTeeth :: Int,
    -- | From the pitch line to the flat back.  What this leaves behind the
    -- roots is the thickness of the bar, so it has to be more than the
    -- 'dedendum' and the backlash together.
    rackDepth :: Double,
    -- | Along the axis of the gear.
    rackHeight :: Double,
    -- | The helix angle of the /gear/, in radians and signed, just as it is
    -- given to 'herringbone'.
    rackHelix :: Double,
    -- | Clearance to the gear, measured normal to the surface of the teeth.
    rackBacklash :: Double
  }
  deriving stock (Show, Eq)

-- | From one tooth to the next: how far the rack moves for each tooth the gear
-- turns.  A full turn of @n@ teeth is @n@ of these.
rackPitch :: Involute -> Double
rackPitch i = pi * i.module'

-- | The same, square to the teeth.
normalPitch :: Involute -> Rack -> Double
normalPitch i r = rackPitch i * cos r.rackHelix

rackLength :: Involute -> Rack -> Double
rackLength i r = fromIntegral r.rackTeeth * rackPitch i

-- | From the pitch line of the rack to the axis of an @n@-tooth gear.
rackDistance :: Involute -> Int -> Double
rackDistance i n = pitchRadius i n + i.shift * i.module'

-- | The land on top of a tooth, after the backlash is cut.  It is measured
-- square to the tooth, which is the width that has to print.
rackTipThickness :: Involute -> Rack -> Double
rackTipThickness i r = 2 * halfWidth i r (tipX i r)

-- | Half the thickness of a tooth at a distance from the pitch line, square to
-- the helix.  Taking the backlash off here, rather than in the plane of the
-- gear's profile, is what makes it the true gap.
halfWidth :: Involute -> Rack -> Double -> Double
halfWidth i r x = (rackPitch i / 4 - x * tan i.pressureAngle) * cos r.rackHelix - flankCut i r

-- | How much narrower the backlash makes a tooth on either side.
flankCut :: Involute -> Rack -> Double
flankCut i r = r.rackBacklash * sqrt (1 + (tan i.pressureAngle * cos r.rackHelix) ** 2)

-- | Where a tooth has a given half thickness: 'halfWidth' the other way round.
atHalfWidth :: Involute -> Rack -> Double -> Double
atHalfWidth i r w =
  (rackPitch i / 4 - (w + flankCut i r) / cos r.rackHelix) / tan i.pressureAngle

-- | The tips and the roots of the teeth.  At a steep pressure angle the flanks
-- can meet before they get to either, and the tooth or the space ends there.
tipX, rootX :: Involute -> Rack -> Double
tipX i r = min (i.addendum - r.rackBacklash) (atHalfWidth i r 0)
rootX i r =
  max
    (-(i.dedendum + r.rackBacklash))
    (atHalfWidth i r (normalPitch i r / 2))

-- | The rack.
--
-- Straight teeth stay prisms when they slant, so unlike 'herringbone' this
-- needs no slices: each half is one long extrusion of the section square to
-- the teeth, leaned over by the helix angle and trimmed.
rack :: Involute -> Rack -> Form'
rack i r = (\c -> [c, mirror (V3 0 0 1) c]) ## half
  where
    beta = r.rackHelix
    len = rackLength i r
    h = r.rackHeight / 2
    half =
      rotate (-beta) (V3 1 0 0) (linearExtrude reach True 10 0 section)
        <&&> translate (V3 0 0 (h / 2)) (box (V3 (4 * (r.rackDepth + i.addendum)) len h))
    -- Enough teeth past the ends to fill the corners that the slant leaves.
    extra = 1 + ceiling (h * abs (tan beta) / rackPitch i) :: Int
    pitch = normalPitch i r
    end = pitch * (fromIntegral r.rackTeeth / 2 + fromIntegral extra)
    reach = 2 * (h + end * abs (sin beta)) / cos beta + 1
    (tip, root) = (tipX i r, rootX i r)
    (wTip, wRoot) = (halfWidth i r tip, halfWidth i r root)
    section =
      polygon
        ( [V2 (-r.rackDepth) (-end), V2 root (-end)]
            <> foldMap profile [0 .. r.rackTeeth + 2 * extra - 1]
            <> [V2 root end, V2 (-r.rackDepth) end]
        )
        []
        Nothing
    profile k =
      let y = pitch * (fromIntegral k + 0.5) - end
       in [V2 root (y - wRoot), V2 tip (y - wTip), V2 tip (y + wTip), V2 root (y + wRoot)]

-- | Put an @n@-tooth gear in mesh with the rack, its axis @y@ along from the
-- middle and turned as rolling there would turn it.
--
-- It takes the gear as 'gear' and 'herringbone' leave it, on the z axis, along
-- with anything that turns with it.
onRack :: Involute -> Rack -> Int -> Double -> Form' -> Form'
onRack i r n y =
  translate (V3 (rackDistance i n) y 0) . rotate turn (V3 0 0 1)
  where
    -- The space before the gear's first tooth goes over a tooth of the rack.
    -- Its middle is half a tooth's pitch back from that of the tooth.
    space = toothPhase n - pi / fromIntegral n
    -- With an even number of teeth, the middle of the rack is a space.
    middle = if even r.rackTeeth then rackPitch i / 2 else 0
    turn = pi - space + (y - middle) / pitchRadius i n
