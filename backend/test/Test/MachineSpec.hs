module Test.MachineSpec (spec) where

import Data.Either (isLeft)
import Test.Hspec

import State.ApplicationMachine
import Types.Publish

spec :: Spec
spec = do
  it "allows exactly the specified transitions" $ do
    let reachable status = [to | (_, to) <- legalTargets True status]
    reachable Drafted `shouldBe` [Sent, Withdrawn]
    reachable Sent `shouldBe` [Interviewing, Rejected, Withdrawn]
    reachable Interviewing `shouldBe` [Offer, Rejected, Withdrawn]
  it "treats Offer, Rejected and Withdrawn as terminal" $
    concatMap (legalTargets True) [Offer, Rejected, Withdrawn] `shouldBe` []
  it "does not send without a resume snapshot" $ do
    runApplicationCommand False Drafted MarkSent `shouldSatisfy` isLeft
    runApplicationCommand True Drafted MarkSent `shouldBe` Right Sent
  it "withdraws a draft that was never sent, with or without a resume" $ do
    runApplicationCommand False Drafted Withdraw `shouldBe` Right Withdrawn
    runApplicationCommand True Drafted Withdraw `shouldBe` Right Withdrawn
  it "does not let a draft skip to interviewing, an offer or a rejection" $
    map (runApplicationCommand True Drafted) [StartInterviewing, ReceiveOffer, MarkRejected]
      `shouldSatisfy` all isLeft
