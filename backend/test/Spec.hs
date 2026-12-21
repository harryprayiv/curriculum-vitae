module Main (main) where

import Test.Hspec

import qualified Test.DecideSpec
import qualified Test.ExportSpec
import qualified Test.ICalSpec
import qualified Test.ImdbPasteSpec
import qualified Test.ImportSpec
import qualified Test.MachineSpec
import qualified Test.PhotonSpec
import qualified Test.PlaceStyleSpec
import qualified Test.QuerySpec
import qualified Test.ResolveSpec
import qualified Test.RollSpec
import qualified Test.SkillsPeopleSpec
import qualified Test.TokenSpec
import qualified Test.WireSpec
import qualified Test.WorkLogSpec

main :: IO ()
main = hspec $ do
  describe "Domain.Query" Test.QuerySpec.spec
  describe "Domain.Decide" Test.DecideSpec.spec
  describe "Domain.Resolve" Test.ResolveSpec.spec
  describe "State.ApplicationMachine" Test.MachineSpec.spec
  describe "Domain.Token" Test.TokenSpec.spec
  describe "Import" Test.ImportSpec.spec
  describe "Adapter.ImdbPaste" Test.ImdbPasteSpec.spec
  describe "Rolls" Test.RollSpec.spec
  describe "Skills and people" Test.SkillsPeopleSpec.spec
  describe "Adapter.ICal" Test.ICalSpec.spec
  describe "Work log" Test.WorkLogSpec.spec
  describe "Wire format" Test.WireSpec.spec
  describe "Places and styles" Test.PlaceStyleSpec.spec
  describe "Adapter.Photon" Test.PhotonSpec.spec
  describe "Exports" Test.ExportSpec.spec
