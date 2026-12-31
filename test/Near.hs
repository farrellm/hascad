module Near (shouldBeNear) where

import Test.Hspec

-- | Equal to within the slack a couple of transcendental round trips leave.
shouldBeNear :: Double -> Double -> Expectation
shouldBeNear a b = abs (a - b) `shouldSatisfy` (< 1e-9)

infix 1 `shouldBeNear`
