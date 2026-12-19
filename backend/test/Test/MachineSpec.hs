module Test.MachineSpec (spec) where

import Data.Either (isLeft)
import Test.Hspec

import State.ApplicationMachine
import Types.Publish

spec :: Spec
spec = do
  it "allows exactly the specified transitions" $ do
    let reachable status = [to | (_, to) <- legalTargets True status]
    reachable Drafted `shouldBe` [Sent]
    reachable Sent `shouldBe` [Interviewing, Rejected, Withdrawn]
    reachable Interviewing `shouldBe` [Offer, Rejected, Withdrawn]
  it "treats Offer, Rejected and Withdrawn as terminal" $
    concatMap (legalTargets True) [Offer, Rejected, Withdrawn] `shouldBe` []
  it "does not send without a resume snapshot" $ do
    runApplicationCommand False Drafted MarkSent `shouldSatisfy` isLeft
    runApplicationCommand True Drafted MarkSent `shouldBe` Right Sent
