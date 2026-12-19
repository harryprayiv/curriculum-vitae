module Test.TokenSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Domain.Token
import Fixture (uid)
import Types.Id (Id)
import Types.Publish (ShareToken, Snapshot)

secret :: Secret
secret = Secret "0123456789abcdef0123456789abcdef"

token :: Id ShareToken
token = uid 1

snapshot :: Id Snapshot
snapshot = uid 2

check :: Secret -> T.Text -> Id Snapshot -> Bool
check s presented against = maybe False (\(_, ok) -> ok against) (verifyToken s presented)

spec :: Spec
spec = do
  let signed = signToken secret token snapshot
  it "verifies its own signature" $
    check secret signed snapshot `shouldBe` True
  it "names the token it was issued for" $
    fmap fst (verifyToken secret signed) `shouldBe` Just token
  it "fails for another snapshot" $
    check secret signed (uid 3) `shouldBe` False
  it "fails under another key" $
    check (Secret "ffffffffffffffffffffffffffffffff") signed snapshot `shouldBe` False
  it "fails when the signature is altered" $
    check secret (T.init signed <> (if T.last signed == 'A' then "B" else "A")) snapshot `shouldBe` False
  it "rejects strings of the wrong shape" $ do
    fmap fst (verifyToken secret "nonsense") `shouldBe` Nothing
    fmap fst (verifyToken secret "") `shouldBe` Nothing
