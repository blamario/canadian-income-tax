{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Paths_canadian_income_tax (getDataDir)
import Tax.Canada.Federal (Forms (..), formLabelsForProvince)
import Tax.Canada.Federal qualified as Federal
import Tax.Canada.Federal.Schedule6 qualified as Schedule6
import Tax.Canada.Federal.Schedule7 qualified as Schedule7
import Tax.Canada.Federal.Schedule8 qualified as Schedule8
import Tax.Canada.Federal.Schedule9 qualified as Schedule9
import Tax.Canada.Federal.Schedule11 qualified as Schedule11
import Tax.Canada.FormKey (FormKey)
import Tax.Canada.FormKey qualified as FormKey
import Tax.Canada.Province.AB qualified as AB
import Tax.Canada.Province.BC qualified as BC
import Tax.Canada.Province.MB qualified as MB
import Tax.Canada.Province.ON qualified as ON
import Tax.Canada.T1 (fixT1, t1FieldsForProvince, t1LabelsForProvince)
import Tax.FDF qualified as FDF

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.CAProvinceCodes qualified as Province
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy (fromStrict)
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Map qualified as Map
import GHC.Stack (HasCallStack)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (die)
import System.FilePath.Posix (combine, (</>))
import Rank2 qualified
import Text.FDF.PDF (fieldLabels, parsePDF)
import Text.FDF (parse, serialize)

import Test.Tasty
import Test.Tasty.Golden
import Test.Tasty.HUnit (assertFailure, testCase)

main :: IO ()
main = do
  dataDir <- getDataDir
  regression <- listDirectory inputDir >>= traverse test
  defaultMain $ testGroup "Regression" (regression <> [fieldLabelTests dataDir])

rootDir, inputDir, outputDir, referenceDir :: FilePath
rootDir = combine "test" "regression"
inputDir = combine rootDir "inputs"
outputDir = combine rootDir "outputs"
referenceDir = combine rootDir "reference"

test :: FilePath -> IO TestTree
test path = do
  let inputPath = combine inputDir path
  isDir <- liftIO (doesDirectoryExist inputPath)
  if isDir
    then testReturn path
    else testT1 path

testT1 :: FilePath -> IO TestTree
testT1 path = do
  fdfBytes <- ByteString.readFile $ combine inputDir path
  case parse fdfBytes of
    Left err -> die err
    Right fdf ->
      pure $
        goldenVsString path
          (combine referenceDir path)
          (pure $ fromStrict $ serialize $ either error id $ FDF.mapForm ON.t1Fields fixT1 fdf)

testReturn :: FilePath -> IO TestTree
testReturn path = do
  let inputPath = combine inputDir path
  fdfFileNames <- listDirectory inputPath
  fdfBytes <- traverse (ByteString.readFile . combine inputPath) fdfFileNames
  case do fdfs <- traverse parse fdfBytes
          let (inputs, keyedFillables) = foldMap decide $ zip fdfFileNames fdfs
              decide (name, fdf)
                | "t4-" `List.isPrefixOf` name = ([(FormKey.T4, fdf)], [])
                | otherwise = ([], [(formKey name, fdf)])
          loadedInputs <- Federal.loadInputForms inputs
          FDF.mapForms ON.returnFields (ON.fixReturns loadedInputs) $ Map.fromList keyedFillables
    of Left err -> die err
       Right filled
         | let fdfOutputs = fromStrict . serialize <$> filled
               diff ref new = ["diff", "-uw", ref, new]
               verify key fdfOutput
                 | let Just fileName = List.find ((key ==) . formKey) fdfFileNames
                 = pure $ goldenVsStringDiff fileName diff (combine referenceDir $ combine path fileName)
                   $ pure fdfOutput
           -> testGroup path . toList <$> Map.traverseWithKey verify fdfOutputs


-- | Checks that the record of labels committed for every form is the one 'FDF.formLabels' maps from the labels of
-- the form's PDF onto the record of the form's fields
fieldLabelTests :: FilePath -> TestTree
fieldLabelTests dataDir = testGroup "Field labels" $
  (t1 <$> [(Province.ON, "5006-r"), (Province.AB, "5009-r"), (Province.MB, "5000-r"), (Province.NL, "5001-r"),
            (Province.QC, "5005-r"), (Province.BC, "5010-r"), (Province.YT, "5011-r"), (Province.NT, "5012-r"),
            (Province.NU, "5014-r")])
  <> [labelledAsInPDF dataDir "428/5006-c-fill-25e.pdf" ON.on428Fields ON.on428Labels,
      labelledAsInPDF dataDir "479/5006-tc-fill-25e.pdf" ON.on479Fields ON.on479Labels,
      labelledAsInPDF dataDir "428/5009-c-fill-25e.pdf" AB.ab428Fields AB.ab428Labels,
      labelledAsInPDF dataDir "428/5010-c-fill-25e.pdf" BC.bc428Fields BC.bc428Labels,
      labelledAsInPDF dataDir "479/5010-tc-fill-25e.pdf" BC.bc479Fields BC.bc479Labels,
      labelledAsInPDF dataDir "428/5007-c-fill-25e.pdf" MB.mb428Fields MB.mb428Labels,
      labelledAsInPDF dataDir "5000-s6-fill-25e.pdf" Schedule6.schedule6Fields federal.schedule6,
      labelledAsInPDF dataDir "5000-s7-fill-25e.pdf" Schedule7.schedule7Fields federal.schedule7,
      labelledAsInPDF dataDir "5000-s8-fill-25e.pdf" Schedule8.schedule8Fields federal.schedule8,
      labelledAsInPDF dataDir "5000-s9-fill-25e.pdf" Schedule9.schedule9Fields federal.schedule9,
      labelledAsInPDF dataDir "5000-s11-fill-25e.pdf" Schedule11.schedule11Fields federal.schedule11]
  where t1 (province, pdf) = labelledAsInPDF dataDir ("T1" </> pdf <> "-fill-25e.pdf")
                                            (t1FieldsForProvince province) (t1LabelsForProvince province)
        -- the schedules' labels are the same for every province
        federal = formLabelsForProvince Province.ON

labelledAsInPDF :: (Eq (g FDF.FieldLabel), Show (g FDF.FieldLabel), Rank2.Traversable g)
                => FilePath -> FilePath -> g FDF.FieldConst -> g FDF.FieldLabel -> TestTree
labelledAsInPDF dataDir pdf fields labels = testCase pdf $ do
  pdfBytes <- ByteString.readFile $ dataDir </> "pdf" </> pdf
  pdfLabels <- either (assertFailure . ("Reading the form: " <>)) pure $ parsePDF pdfBytes >>= fieldLabels
  let regenerated = FDF.formLabels pdfLabels fields
  when (regenerated /= labels) $ assertFailure $
    "The committed labels differ from what the PDF gives; regenerate them with generate-field-labels.\n"
    <> firstDifference (show regenerated) (show labels)

-- | The two texts around their first differing character
firstDifference :: String -> String -> String
firstDifference regenerated committed = "regenerated: " <> context regenerated <> "\ncommitted:    " <> context committed
  where common = length $ takeWhile id $ zipWith (==) regenerated committed
        context = take 120 . drop (common - 60)

formKey :: HasCallStack => FilePath -> FormKey
formKey "5000-s6-fill-25e.fdf" = FormKey.Schedule6
formKey "5000-s8-fill-25e.fdf" = FormKey.Schedule8
formKey "5006-c-fill-25e.fdf" = FormKey.Provincial428
formKey "5006-r-fill-25e.fdf" = FormKey.T1
formKey "t4-fill-25e.fdf" = FormKey.T4
formKey name = error ("File name " <> name <> " is not recognized as a form.")
