module Component.RackSpec (spec) where

import Component.Gear
import Component.Rack
import Data.Text qualified as T
import Graphics.Scad
import Test.Hspec

shouldBeNear :: Double -> Double -> Expectation
shouldBeNear a b = abs (a - b) `shouldSatisfy` (< 1e-9)

infix 1 `shouldBeNear`

spec :: Spec
spec = do
  let i = defaultInvolute 2
      r =
        Rack
          { rackTeeth = 10,
            rackDepth = 6,
            rackHeight = 10,
            rackHelix = pi / 6,
            rackBacklash = 0
          }

  describe "derived lengths" $ do
    it "moves a gear's pitch circumference in one turn" $
      12 * rackPitch i `shouldBeNear` tau * pitchRadius i 12
    it "is a whole number of teeth long" $
      rackLength i r `shouldBeNear` 20 * pi
    it "stands off a shifted gear by exactly the shift" $
      rackDistance (shifted 0.3 i) 12 `shouldBeNear` 12 + 0.6

  describe "rackTipThickness" $ do
    it "is the thickness at the pitch line less what the flanks converge by" $
      rackTipThickness i r {rackHelix = 0}
        `shouldBeNear` pi
        - 4 * tan i.pressureAngle
    it "takes nothing from the hand of the helix" $
      rackTipThickness i r `shouldBeNear` rackTipThickness i r {rackHelix = -(pi / 6)}
    it "gives land up to the backlash" $
      rackTipThickness i r {rackBacklash = 0.3}
        `shouldSatisfy` (< rackTipThickness i r)
    it "stops where the flanks meet" $
      rackTipThickness i {pressureAngle = pi / 4} r `shouldBeNear` 0

  describe "rack" $
    it "draws the half that it mirrors only by leaning a straight extrusion" $ do
      let out = renderText (rack i r)
      T.count "twist = 0.0" out `shouldBe` T.count "linear_extrude" out
      T.count "NaN" out `shouldBe` 0
