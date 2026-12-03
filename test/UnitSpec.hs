module UnitSpec (spec) where

import Test.Hspec

spec :: Spec
spec = do

    describe "my dummy test" $ do
        it "performs dummy test" $
            0 `shouldBe` (0 :: Int)

        it "another dummy test" $
            1 `shouldBe` (1 :: Int)

    describe "my dummy test v2" $ do
        it "yet another dummy test" $
            2 `shouldBe` (2 :: Int)
