module Test.PagesSpec (spec) where

import Test.Hspec

import Render.Pages (pdfPageCount)

spec :: Spec
spec = do
  it "reads the count of the page tree" $
    pdfPageCount "%PDF-1.7\n1 0 obj\n<</Type/Pages/Count 3/Kids[2 0 R 3 0 R 4 0 R]>>\nendobj\n" `shouldBe` Just 3
  it "reads it with spaces between the names" $
    pdfPageCount "1 0 obj << /Type /Pages /Kids [2 0 R] /Count 12 >> endobj" `shouldBe` Just 12
  it "takes the root of a tree with inner nodes, which holds the total" $
    pdfPageCount "1 0 obj<</Type/Pages/Count 2/Kids[]>>endobj 2 0 obj<</Type/Pages/Count 7/Kids[]>>endobj 3 0 obj<</Type/Pages/Count 5/Kids[]>>endobj"
      `shouldBe` Just 7
  it "does not take a page for the page tree, or an outline's count for a page count" $
    pdfPageCount "1 0 obj<</Type/Page/Parent 2 0 R>>endobj 4 0 obj<</Type/Outlines/Count 9>>endobj 2 0 obj<</Type/Pages/Count 1/Kids[1 0 R]>>endobj"
      `shouldBe` Just 1
  it "gives nothing for bytes with no page tree" $ do
    pdfPageCount "%PDF-stub" `shouldBe` Nothing
    pdfPageCount "" `shouldBe` Nothing
