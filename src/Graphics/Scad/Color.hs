-- | Coloring models, for preview and for multi-material printing.
--
-- OpenSCAD carries @color()@ through to 3MF export, so a model colored here
-- arrives in a slicer with its colors attached.
module Graphics.Scad.Color
  ( Paint (..),
    Color (..),
    Colorable (..),
    css,
    rgb,
  )
where

import Effectful (Eff)
import Graphics.Scad.Boolean (Part (..), Signed (..))
import Graphics.Scad.Model

-- | Things that can be given a color.
--
-- When colors are nested, OpenSCAD lets the outer one win: coloring a model
-- recolors everything inside it, whatever color its pieces already had.
class Colorable a where
  color :: Color -> a -> a

instance Colorable (Model d) where
  color = Colored

instance Colorable (Eff es (Model d)) where
  color c = fmap (Colored c)

-- | Colors the material only.  The walls of a cut take the color of the
-- cutter, so coloring cuts would paint a part's color onto its neighbours;
-- leaving them uncolored leaves those walls uncolored too, unless an outer
-- 'color' covers the realized model.
--
-- That includes a part's cuts through its own material: the bore of a boss
-- with a hole comes out uncolored, and a multi-material slicer gives it the
-- default filament.  To color every face of one part, color it after
-- realizing it:
--
-- > color "red" (realize (positive (cylinder 4 6) <> negative (cylinder 10 2)))
instance (Colorable a) => Colorable (Part a) where
  color c (Part xs) = Part (fmap paintSign xs)
    where
      paintSign (Positive x) = Positive (color c x)
      paintSign n@(Negative _) = n

-- | An opaque CSS color name or @#rrggbb@ string.  A string literal does the
-- same; this is for a name that is not a literal.
css :: Text -> Color
css n = Color (Css n) 1

-- | An opaque color from red, green and blue components in @[0, 1]@.
rgb :: Double -> Double -> Double -> Color
rgb r g b = Color (Rgb r g b) 1
