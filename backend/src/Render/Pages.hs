module Render.Pages (pdfPageCount) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (isDigit, isSpace)
import Data.Maybe (mapMaybe)

-- How many pages a PDF has, read from its page tree (D83).
--
-- A page tree node is an object with /Type /Pages and /Count n, where n is
-- the number of pages under that node. The root node therefore carries
-- the total, and it is the largest count in the file. Typst writes these
-- objects uncompressed. Nothing when the file has no such object, which
-- is the case for a PDF whose objects are all inside compressed streams.
pdfPageCount :: ByteString -> Maybe Int
pdfPageCount bytes = case mapMaybe countOf (objects bytes) of
  [] -> Nothing
  counts -> Just (maximum counts)
  where
    objects b
      | B.null b = []
      | otherwise =
          let (object, rest) = B.breakSubstring "endobj" b
           in object : objects (B.drop 6 rest)

    countOf object
      | isPages object = numberAfter "/Count" object
      | otherwise = Nothing

    -- /Type/Pages or /Type /Pages, and not /Type/Page.
    isPages object = any pagesAt (B.findIndices (== '/') object)
      where
        pagesAt i =
          let after = B.drop i object
           in "/Type" `B.isPrefixOf` after
                && "/Pages" `B.isPrefixOf` B.dropWhile isSpace (B.drop 5 after)

    numberAfter key object =
      let (_, rest) = B.breakSubstring key object
          digits = B.takeWhile isDigit (B.dropWhile isSpace (B.drop (B.length key) rest))
       in if B.null rest || B.null digits then Nothing else fst <$> B.readInt digits
