{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generates the /FieldLabels/ modules: for every PDF form, a record of its fields' labels in the shape of the
-- record of their paths, the /FieldNames/ module.  The labels are the tooltips the form's author gave the fields,
-- which @Text.FDF.PDF.fieldLabels@ extracts.
--
-- > generate-field-labels [PACKAGE-ROOT]
--
-- The package root, the current directory by default, holds the @data@ and @src@ directories.  Every module is
-- rewritten, so nothing is edited by hand after generation.

module Main (main) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Char (isAlpha, toLower)
import Data.Functor.Const (Const (Const, getConst))
import Data.List (intercalate)
import Data.Monoid (Any (Any, getAny))
import Data.Semigroup (Sum (Sum, getSum))
import Data.String (fromString)
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Builder (Builder)
import Data.Text.Lazy.Builder qualified as Builder
import Rank2 qualified
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((<.>), (</>))
import Text.FDF.PDF (fieldLabels, parsePDF)

import PrintLabels (printer)
import Tax.Canada.Federal.Schedule6 qualified as Schedule6
import Tax.Canada.Federal.Schedule7 qualified as Schedule7
import Tax.Canada.Federal.Schedule8 qualified as Schedule8
import Tax.Canada.Federal.Schedule9 qualified as Schedule9
import Tax.Canada.Federal.Schedule11 qualified as Schedule11
import Tax.Canada.Province.AB qualified as AB
import Tax.Canada.Province.BC qualified as BC
import Tax.Canada.Province.MB qualified as MB
import Tax.Canada.Province.NB qualified as NB
import Tax.Canada.Province.NL qualified as NL
import Tax.Canada.Province.ON qualified as ON
import Tax.Canada.Province.QC qualified as QC
import Tax.Canada.Territory.NT qualified as NT
import Tax.Canada.Territory.NU qualified as NU
import Tax.Canada.Territory.YT qualified as YT
import Tax.FDF

-- | The text of the module generated for a form
data Form = Form {
   formModule :: String,        -- ^ the module's name
   formPdf :: FilePath,         -- ^ the form's PDF, relative to the @data/pdf@ directory
   formDescription :: String,   -- ^ the form, for the module's documentation
   formDefinition :: String,    -- ^ the name and the type of the labels, e.g. @t1Labels :: T1 FieldLabel@
   formImports :: [String]}     -- ^ the modules defining the record types the labels record is built of

-- | A form to generate the labels of, the record of its fields to map them onto, and a printer of the record of
-- labels
data Job = forall form. (Rank2.Foldable form, Rank2.Traversable form) =>
           Job Form (form FieldConst) (form FieldLabel -> Builder)

t1Form :: FilePath -> String -> String -> Form
t1Form pdf province module' = Form{
   formModule = module',
   formPdf = "T1" </> pdf,
   formDescription = "the T1 form of " <> province,
   formDefinition = "t1Labels :: T1 FieldLabel",
   formImports = ["import Tax.Canada.Shared (SubCalculation (..), TaxIncomeBracket (..))",
                  "import Tax.Canada.T1.Types"]}

provincialForm :: String -> String -> FilePath -> [String] -> Form
provincialForm directory name pdf shared = Form{
   formModule = "Tax.Canada.Province." <> directory <> "." <> name <> ".FieldLabels",
   formPdf = pdf,
   formDescription = "the form " <> name,
   formDefinition = lowerPrefix name <> "Labels :: " <> name <> " FieldLabel",
   formImports = ["import Tax.Canada.Shared (" <> intercalate ", " shared <> ")",
                  "import Tax.Canada.Province." <> directory <> "." <> name <> ".Types"]}

scheduleForm :: String -> Form
scheduleForm name = Form{
   formModule = "Tax.Canada.Federal." <> name <> ".FieldLabels",
   formPdf = "5000-s" <> drop 8 name <> "-fill-25e.pdf",
   formDescription = "the federal Schedule " <> drop 8 name,
   formDefinition = lowerPrefix name <> "Labels :: " <> name <> " FieldLabel",
   formImports = ["import Tax.Canada.Federal." <> name]
                 <> ["import Tax.Canada.Shared (SubCalculation (..))" | name /= "Schedule9"]}

taxCreditForms :: [String]
taxCreditForms = ["BaseCredit (..)", "MedicalExpenses (..)", "TaxIncomeBracket (..)", "SubCalculation (..)"]

jobs :: [Job]
jobs = [
   Job (t1Form "5006-r-fill-25e.pdf" "Ontario" "Tax.Canada.T1.FieldLabels.ON")
       ON.t1Fields ($(printer 'ON.t1Fields) 0),
   Job (t1Form "5009-r-fill-25e.pdf" "Alberta" "Tax.Canada.T1.FieldLabels.AB")
       AB.t1Fields ($(printer 'AB.t1Fields) 0),
   Job (t1Form "5000-r-fill-25e.pdf"
            "Manitoba, New Brunswick, Nova Scotia, Prince Edward Island, and Saskatchewan"
            "Tax.Canada.T1.FieldLabels.NB")
       NB.t1Fields ($(printer 'NB.t1Fields) 0),
   Job (t1Form "5001-r-fill-25e.pdf" "Newfoundland and Labrador" "Tax.Canada.T1.FieldLabels.NL")
       NL.t1Fields ($(printer 'NL.t1Fields) 0),
   Job (t1Form "5005-r-fill-25e.pdf" "Quebec" "Tax.Canada.T1.FieldLabels.QC")
       QC.t1Fields ($(printer 'QC.t1Fields) 0),
   Job (t1Form "5010-r-fill-25e.pdf" "British Columbia" "Tax.Canada.T1.FieldLabels.BC")
       BC.t1Fields ($(printer 'BC.t1Fields) 0),
   Job (t1Form "5011-r-fill-25e.pdf" "Yukon" "Tax.Canada.T1.FieldLabels.YT")
       YT.t1Fields ($(printer 'YT.t1Fields) 0),
   Job (t1Form "5012-r-fill-25e.pdf" "the Northwest Territories" "Tax.Canada.T1.FieldLabels.NT")
       NT.t1Fields ($(printer 'NT.t1Fields) 0),
   Job (t1Form "5014-r-fill-25e.pdf" "Nunavut" "Tax.Canada.T1.FieldLabels.NU")
       NU.t1Fields ($(printer 'NU.t1Fields) 0),
   Job (provincialForm "ON" "ON428" "428/5006-c-fill-25e.pdf" taxCreditForms)
       ON.on428Fields ($(printer 'ON.on428Fields) 0),
   Job (provincialForm "ON" "ON479" "479/5006-tc-fill-25e.pdf" ["SubCalculation (..)"])
       ON.on479Fields ($(printer 'ON.on479Fields) 0),
   Job (provincialForm "AB" "AB428" "428/5009-c-fill-25e.pdf" taxCreditForms)
       AB.ab428Fields ($(printer 'AB.ab428Fields) 0),
   Job (provincialForm "BC" "BC428" "428/5010-c-fill-25e.pdf" taxCreditForms)
       BC.bc428Fields ($(printer 'BC.bc428Fields) 0),
   Job (provincialForm "BC" "BC479" "479/5010-tc-fill-25e.pdf" ["SubCalculation (..)"])
       BC.bc479Fields ($(printer 'BC.bc479Fields) 0),
   Job (provincialForm "MB" "MB428" "428/5007-c-fill-25e.pdf" taxCreditForms)
       MB.mb428Fields ($(printer 'MB.mb428Fields) 0),
   Job (scheduleForm "Schedule6") Schedule6.schedule6Fields ($(printer 'Schedule6.schedule6Fields) 0),
   Job (scheduleForm "Schedule7") Schedule7.schedule7Fields ($(printer 'Schedule7.schedule7Fields) 0),
   Job (scheduleForm "Schedule8") Schedule8.schedule8Fields ($(printer 'Schedule8.schedule8Fields) 0),
   Job (scheduleForm "Schedule9") Schedule9.schedule9Fields ($(printer 'Schedule9.schedule9Fields) 0),
   Job (scheduleForm "Schedule11") Schedule11.schedule11Fields ($(printer 'Schedule11.schedule11Fields) 0)]

main :: IO ()
main = do
   root <- getArgs >>= \case
      [] -> pure "."
      [dir] -> pure dir
      _ -> die "usage: generate-field-labels [PACKAGE-ROOT]"
   forM_ jobs $ \(Job form fields printLabels) -> do
      pdfBytes <- ByteString.readFile $ root </> "data" </> "pdf" </> formPdf form
      labels <- either die pure $ parsePDF pdfBytes >>= fieldLabels
      let labelled = formLabels labels fields
          path = root </> "src" </> map (\c -> if c == '.' then '/' else c) (formModule form) <.> "hs"
          noLabel = getAny $ getConst $ Rank2.foldMap (\l -> Const $ Any $ isNoLabel l) labelled
      ByteString.writeFile path $ encodeUtf8 $ toStrict $ Builder.toLazyText $ render form noLabel $ printLabels labelled
      putStrLn $ formModule form <> ": " <> summarize labelled

-- | The source of the module for the form, ending with the labels record printed by the given printer
render :: Form -> Bool -> Builder -> Builder
render form noLabel body = mconcat [
   "{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}\n\n",
   "-- | The labels of the fields of ", fromString (formDescription form),
   ", read from the tooltips of the form\n-- @data/pdf/", fromString (formPdf form),
   "@ by @generate-field-labels@.  Regenerate the module, don't edit it.\n",
   "module ", fromString (formModule form), " (", name, ") where\n\n",
   "import Tax.FDF (FieldLabel (FieldLabel", if noLabel then ", NoLabel" else "", "))\n",
   mconcat [fromString i <> "\n" | i <- formImports form],
   "\n", fromString (formDefinition form), "\n", name, " = ", body, "\n"]
  where name = fromString $ takeWhile (/= ' ') $ formDefinition form

-- | The numbers of the fields in the labels record: all, without a label, and with choices
summarize :: Rank2.Foldable form => form FieldLabel -> String
summarize = (\(total, unlabelled, choices) ->
                show (getSum total) <> " fields, " <> show (getSum unlabelled) <> " unlabelled, "
                <> show (getSum choices) <> " with choices")
          . getConst
          . Rank2.foldMap (\l -> Const (Sum 1 :: Sum Int, Sum $ fromEnum $ isBlank l,
                                         Sum $ fromEnum $ not $ null $ choicesOf l))
  where isBlank (FieldLabel [] Nothing _) = True
        isBlank _ = False
        choicesOf FieldLabel{choices} = choices
        choicesOf NoLabel = []

-- | Lowercases the letters at the start of a name, as far as its first digit: @ON479@ to @on479@
isNoLabel :: FieldLabel a -> Bool
isNoLabel NoLabel = True
isNoLabel _ = False

lowerPrefix :: String -> String
lowerPrefix (c : cs) | isAlpha c = toLower c : lowerPrefix cs
                    | otherwise = c : cs
lowerPrefix [] = []
