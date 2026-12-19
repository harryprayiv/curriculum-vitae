module Test.QuerySpec (spec) where

import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import Domain.Library (Library (..))
import Domain.Query (satisfies)
import Fixture
import Types.Compose (Query (..))
import Types.Core (Namespace (..), Tag)
import Types.Id (Id)

holds :: [Id Tag] -> Query -> Bool
holds = satisfies (libTags baseLibrary)

genQuery :: H.Gen Query
genQuery =
  Gen.recursive
    Gen.choice
    [ pure QTrue
    , QTag <$> Gen.element [tagHaskell, tagNix, tagLighting, tagSenior]
    , QNamespace <$> Gen.enumBounded
    ]
    [ QAnd <$> Gen.list (Range.linear 0 3) genQuery
    , QOr <$> Gen.list (Range.linear 0 3) genQuery
    , QNot <$> genQuery
    ]

genTags :: H.Gen [Id Tag]
genTags = Gen.subsequence [tagHaskell, tagNix, tagLighting, tagSenior]

spec :: Spec
spec = do
  it "QTrue admits an item with no tags" $
    holds [] QTrue `shouldBe` True
  it "QTag needs the tag" $ do
    holds [tagHaskell] (QTag tagHaskell) `shouldBe` True
    holds [tagNix] (QTag tagHaskell) `shouldBe` False
  it "QNamespace needs some tag in the namespace" $ do
    holds [tagHaskell] (QNamespace Lang) `shouldBe` True
    holds [tagNix] (QNamespace Lang) `shouldBe` False
  it "an empty AND holds and an empty OR does not" $ do
    holds [] (QAnd []) `shouldBe` True
    holds [] (QOr []) `shouldBe` False
  it "NOT is an involution" $ hedgehog $ do
    q <- H.forAll genQuery
    tags <- H.forAll genTags
    holds tags (QNot (QNot q)) H.=== holds tags q
  it "obeys De Morgan" $ hedgehog $ do
    qs <- H.forAll (Gen.list (Range.linear 0 4) genQuery)
    tags <- H.forAll genTags
    holds tags (QNot (QAnd qs)) H.=== holds tags (QOr (map QNot qs))
