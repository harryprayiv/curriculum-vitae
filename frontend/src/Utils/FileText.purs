module Utils.FileText (readChosenFile) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign (readString)
import Web.Event.Event (Event, EventType(..), target)
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.File.File as File
import Web.File.FileList as FileList
import Web.File.FileReader as FileReader
import Web.HTML.HTMLInputElement as Input

-- Read the file chosen in an <input type="file"> as text, given the
-- input's change event. The browser reads the file; nothing is uploaded
-- until the caller sends the text.
readChosenFile :: Event -> (Either String String -> Effect Unit) -> Effect Unit
readChosenFile event done =
  case target event >>= Input.fromEventTarget of
    Nothing -> done (Left "The file chooser could not be read.")
    Just input -> do
      chosen <- Input.files input
      case chosen >>= FileList.item 0 of
        Nothing -> done (Left "No file was chosen.")
        Just file -> do
          reader <- FileReader.fileReader
          loaded <- eventListener \_ -> do
            value <- FileReader.result reader
            done case runExcept (readString value) of
              Left _ -> Left "The file is not text."
              Right text -> Right text
          failed <- eventListener \_ -> done (Left "The file could not be read.")
          addEventListener (EventType "load") loaded false (FileReader.toEventTarget reader)
          addEventListener (EventType "error") failed false (FileReader.toEventTarget reader)
          FileReader.readAsText (File.toBlob file) reader
