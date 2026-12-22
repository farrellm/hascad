-- | A snake cube: 27 blocks in a chain that prints in one piece, already
-- jointed, and folds into a cube three blocks wide.
--
-- Unlike the wooden puzzle, whose blocks all turn, every fifth joint is a hinge
-- instead. Two of the hinges have to be folded to solve it, and two have to be
-- left straight.
--
-- Each block is modelled about its own center with z up. Its front, towards y,
-- faces the block before it, and the next is behind it or to one side. The front
-- holds the socket of a swivel or the fork of a hinge; the other half of the
-- next joint sticks out where the next block is.
module Snake where

import Component.Clevis
import Component.Swivel
import Graphics.Scad

render :: IO ()
render = do
  writeScad "snake.scad" snake1
  writeScad "snake-solved.scad" solved

-- | The snake lying flat with every hinge straight: the pose to print in.
snake1 :: Form'
snake1 = fa 3 . fs 0.3 . translate (V3 0 0 (side / 2)) $ pose (0 <$ links)

-- | The snake folded up, only to look at and to check.
solved :: Form'
solved = fa 3 . fs 0.3 $ pose [l.angle | l <- links]

-- | From one block to the next.
pitch :: Double
pitch = 15

-- | Between parts that move against each other, and between the blocks.
clearance :: Double
clearance = 0.3

-- | The size of a block.
side :: Double
side = pitch - clearance

-- | Turns about the middle of the block that has the fork, so that the block
-- before it folds up to sit exactly on top.
hinge :: Clevis
hinge =
  Clevis
    { width = side,
      radius = side / 2,
      thickness = 5,
      cone = 2.8,
      clearance = clearance
    }

-- | The slot of a fork comes out at the back of its block, less than 3 mm above
-- the middle. A thicker neck on the plug there would stick into the slot.
swivel :: Swivel
swivel = Swivel {neck = 2.4, radius = 5.5, clearance = clearance}

data Joint = Hinged | Swivelled
  deriving stock (Eq, Show)

-- | A block after the first, and its joint to the one before.
data Link = Link
  { joint :: Joint,
    -- | Quarter turns to the left that the chain takes here when it lies flat.
    turn :: Int,
    -- | How far the joint is turned when the puzzle is solved.
    angle :: Double
  }
  deriving stock (Show)

-- | The whole chain, with each joint turned by an angle. The hinges only go
-- from 0 to a right angle.
pose :: [Double] -> Form'
pose as = foldl' add (block Nothing 0 (joints !!? 0)) (zip (zip links as) (zip (0 : turns) rears))
  where
    joints = [l.joint | l <- links]
    turns = [l.turn | l <- links]
    rears = (Just <$> drop 1 joints) <> [Nothing]
    add before ((l, a), (t, rear)) =
      block (Just l.joint) l.turn rear
        <||> move l.joint a (translate (V3 0 pitch 0) (quarters (-t) before))
    move Hinged = bend
    move Swivelled = spin

-- | A block, from the joint at its front, the turn to its next joint, and that
-- joint.
--
-- The sphere rounds off the corners, and leaves the bottom edges just clear of
-- the bed, where a squashed first layer could join neighbouring blocks.
block :: Maybe Joint -> Int -> Maybe Joint -> Form'
block front t rear =
  realize $
    positive (cube side <&&> sphere (0.7 * side))
      <> foldMap atFront front
      <> foldMap (fmap (quarters t) . atRear) rear
  where
    atFront Hinged = fork hinge
    atFront Swivelled = translate (V3 0 (side / 2) 0) <$> socket swivel
    atRear Hinged = translate (V3 0 (-pitch) 0) <$> tongue hinge
    atRear Swivelled = translate (V3 0 (-(side / 2 + clearance)) 0) <$> plug swivel

-- | Turn a model to the left, seen from above, by quarter turns.
quarters :: Int -> Form' -> Form'
quarters 0 = id
quarters n = rotate (fromIntegral n * pi / 2) (V3 0 0 1)

-- | Where each block goes in the solved cube.
solution :: [V3 Int]
solution =
  [ V3 0 0 0,
    V3 0 1 0,
    V3 1 1 0,
    V3 1 2 0,
    V3 2 2 0,
    V3 2 1 0,
    V3 2 0 0,
    V3 1 0 0,
    V3 1 0 1,
    V3 2 0 1,
    V3 2 0 2,
    V3 2 1 2,
    V3 2 1 1,
    V3 2 2 1,
    V3 2 2 2,
    V3 1 2 2,
    V3 0 2 2,
    V3 0 1 2,
    V3 1 1 2,
    V3 1 0 2,
    V3 0 0 2,
    V3 0 0 1,
    V3 0 1 1,
    V3 1 1 1,
    V3 1 2 1,
    V3 0 2 1,
    V3 0 2 0
  ]

-- | The blocks, counting from 0, that the solution goes round a corner at by
-- folding a hinge. At its other corners the block itself is a corner.
folded :: [Int]
folded = [10, 20]

-- | The blocks between the two ends, each with the steps into and out of it.
inner :: [(Int, V3 Int, V3 Int)]
inner = zip3 [1 ..] steps (drop 1 steps)
  where
    steps = zipWith (-) (drop 1 solution) solution

-- | Every way to lay the chain flat without blocks landing on each other, as
-- the turn at each inner block.
--
-- Hinges only fold up, so the corner before a folded one can only go one way.
layouts :: [[Int]]
layouts = go [V2 0 1, V2 0 0] (V2 0 1) inner
  where
    go past@(here : _) d ((i, a, b) : rest) = do
      t <- choices i a b rest
      let d' = turned t d
          next = here + d'
      guard (next `notElem` past)
      (t :) <$> go (next : past) d' rest
    go _ _ _ = [[]]
    choices i a b rest
      | a == b || i `elem` folded = [0]
      | (j, _, up) : _ <- rest, j `elem` folded = filter (\t -> above t a b == up) [1, -1]
      | otherwise = [1, -1]
    turned t d@(V2 x y)
      | t == 0 = d
      | otherwise = pure t * V2 (-y) x

-- | The direction that the top of a corner block faces in the solution, from
-- its turn when flat and the steps into and out of it.
above :: Int -> V3 Int -> V3 Int -> V3 Int
above t a b = cross a (pure t * b)

-- | The first layout takes up 5 by 7 blocks.
links :: [Link]
links = snd (mapAccumL link start (zip flat inner)) <> [Link Swivelled 0 0]
  where
    flat = fromMaybe (error "the snake can't lie flat") (listToMaybe layouts)
    -- The first block faces the same way as the second.
    start = case (flat, inner) of
      (t : _, (_, a, b) : _) -> above t a b
      _ -> V3 0 0 1
    -- Carries the direction that the top of the block before faces.
    link up (t, (i, a, b))
      | i `elem` folded = (negate a, Link Hinged t (pi / 2))
      | a == b = (up, Link Hinged t 0)
      | otherwise =
          let up' = above t a b
              left = pure t * b
           in (up', Link Swivelled t (atan2 (up `dot` left) (up `dot` up')))

cross :: V3 Int -> V3 Int -> V3 Int
cross (V3 a b c) (V3 x y z) = V3 (b * z - c * y) (c * x - a * z) (a * y - b * x)

dot :: V3 Int -> V3 Int -> Double
dot a b = fromIntegral (sum (a * b))
