-- | A Haskell DSL for generating OpenSCAD source.
--
-- Models are built in the 'Scad' monad, which carries the ambient
-- tessellation 'Facet' and de-duplicates repeated geometry into OpenSCAD
-- modules.  A model is a value of type @'Scad' 'Shape'@ (two dimensional) or
-- @'Scad' 'Form'@ (three dimensional) — spelled 'Shape'' and 'Form'' — and is
-- turned into source with 'render', 'printScad' or 'writeScad'.
--
-- > tube :: Form'
-- > tube = fn 90 (cylinder 20 5 <-> cylinder 21 3)
--
-- A 'Part' carries cuts as well as material, so a component can bring its
-- own clearance hole to whatever it is added to:
--
-- > boss :: Part Form'
-- > boss = positive (cylinder 4 6) <> negative (cylinder 10 2)
-- >
-- > bracket :: Form'
-- > bracket = realize (positive (box (V3 30 30 2)) <> boss)
--
-- 'color' paints a model or the material of a 'Part', and OpenSCAD keeps
-- the colors when it exports 3MF, which is what a multi-material printer is
-- sliced from:
--
-- > twoTone :: Form'
-- > twoTone = cube 10 <||> color "red" (translate (V3 0 0 7.5) (cube 5))
--
-- This module re-exports the DSL.  Import "Graphics.Scad.Model" as well if you want
-- the AST constructors.
module Graphics.Scad
  ( -- * Models
    Dimension (..),
    KnownDim,
    Model,
    Shape,
    Form,
    Shape',
    Form',
    Module,
    V2 (..),
    V3 (..),
    Radian (..),
    tau,
    phi,

    -- * Building
    Scad,
    HasScad,
    runScad,

    -- * Rendering
    render,
    renderText,
    printScad,
    writeScad,

    -- * Tessellation
    Facet,
    defaultFacet,
    fa,
    fs,
    fn,
    slices,
    askFacet,
    fragments,
    extrudeSlices,

    -- * Two-dimensional primitives
    circle,
    square,
    square',
    rectangle,
    rectangle',
    convex,
    polygon,

    -- * Three-dimensional primitives
    sphere,
    cube,
    cube',
    box,
    box',
    cylinder,
    cylinder',
    cylinder2,
    cylinder2',

    -- * Moving between dimensions
    linearExtrude,
    projection,
    project,
    cut,
    offsetR,
    offsetDelta,

    -- * Transformations
    translate,
    rotate,
    rotate',
    rotate2d,
    scale,
    resize,
    mirror,

    -- * Combining
    SetLike (..),
    Union (..),
    Intersection (..),
    Signed (..),
    Part (..),
    positive,
    negative,
    realize,
    union,
    intersection,
    difference,
    hull,
    minkowski,

    -- * Modifiers
    hidden,
    debug,
    background,

    -- * Color
    Color (..),
    Paint (..),
    Colorable (..),
    css,
    rgb,

    -- * Sharing
    (#),
    (##),
  )
where

import Graphics.Scad.Boolean
import Graphics.Scad.Color
import Graphics.Scad.Dimension (Dimension (..), KnownDim)
import Graphics.Scad.Facet (Facet, defaultFacet, extrudeSlices, fragments)
import Graphics.Scad.Model (Form, Model, Module, Radian (..), Shape, phi, tau)
import Graphics.Scad.Monad
import Graphics.Scad.Primitive
import Graphics.Scad.Render
import Graphics.Scad.Transform
import Graphics.Scad.Vector (V2 (..), V3 (..))
