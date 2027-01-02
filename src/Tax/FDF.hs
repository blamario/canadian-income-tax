{-# LANGUAGE CPP #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Utility functions for dealing with 'FDF' forms

module Tax.FDF (FDFs, FieldConst(..), FieldLabel(..), Entry(..),
                mapForm, mapForm2, mapForms, load, loadAll, store, storeAll, update, updateAll, formKeys, formLabels,
                taxYear, within) where

import Control.Applicative ((<|>))
import Data.Biapplicative (biliftA2, biliftA3)
import Data.Bifunctor (bimap)
import Data.Bitraversable (bisequence)
import Data.CAProvinceCodes qualified as Province
import Data.Char (isDigit, isSpace, isUpper)
import Data.Fixed (Centi)
import Data.Foldable (find)
import Data.Functor.Const (Const (Const, getConst))
import Data.Functor.Identity (Identity (Identity, runIdentity))
import Data.List (elemIndex)
import Data.Map.Lazy (Map)
import Data.Map.Lazy qualified as Map
import Data.Maybe (fromMaybe)
import Data.Semigroup (Endo (Endo, appEndo))
import Data.Semigroup.Cancellative (stripSuffix)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read (decimal)
import Data.Time (Day, MonthOfYear, defaultTimeLocale, formatTime, parseTimeM)
import Rank2 qualified
import Text.FDF (FDF, FieldContent (Children, FieldValue), foldMapWithKey, mapWithKey)
import Text.FDF qualified
import Text.Read (readEither, readMaybe)

-- | A form field path serves to uniquely identify and locate the field inside a form
data FieldConst a = Field {path :: [Text], entry :: Entry a}
                  | NoField

-- | The label of a form field: the numbers of the lines the form prints beside it, if any, the text the form's
-- author gave to explain it, if any, and the texts explaining the options of a field that offers a fixed choice
-- of several
data FieldLabel a = FieldLabel {lineNumbers :: [Text], label :: Maybe Text, choices :: [Text]}
                  | NoLabel
   deriving (Eq, Show)

-- | The type of a single form field value
data Entry a where
  Constant :: (Eq a, Show a) => a -> Entry a -> Entry a
  Count :: Entry Word
  Date :: Entry Day
  ShortDate :: Entry Day
  Year :: Entry Int
  Month :: Entry MonthOfYear
  Province :: Entry Province.Code
  Textual :: Entry Text
  Amount :: Entry Centi
  Percent :: Entry Rational
  Checkbox :: Entry Bool
  RadioButton :: (Eq a, Show a) => [a] -> Entry a
  RadioButtons :: (Bounded a, Enum a, Eq a, Show a) => Int -> Int -> Text -> [a] -> Entry a
  Switch :: Text -> Text -> Text -> Entry Bool
  Switch' :: Text -> Entry Bool

deriving instance Show a => Show (Entry a)

-- | A collection of 'FDF' forms keyed by an identifier. The identifier type must be a lawful instance of 'Ord',
-- 'Read', and 'Show' classes, and its 'show' must be injective and inverse of 'read'.
type FDFs a = Map a FDF

taxYear :: Int
Right (taxYear, _) = decimal CURRENT_PACKAGE_VERSION

-- | Add a head component to a field path
within :: Text -> FieldConst x -> FieldConst x
within root field@Field{path} = field{path = root:path}
within _ NoField = NoField

-- | The list of all field paths inside a form
formKeys :: Rank2.Foldable form => form FieldConst -> [[Text]]
formKeys = flip appEndo [] . Rank2.foldMap addEntry
  where addEntry :: FieldConst a -> Endo [[Text]]
        addEntry NoField = mempty
        addEntry Field{path, entry = Switch yes no leaf} = Endo ([path ++ [yes, leaf], path ++ [no, leaf]] ++)
        addEntry Field{path, entry = Switch' leaf} = Endo ([path ++ [leaf], path ++ [leaf <> "[1]"]] ++)
        addEntry Field{path} = Endo (path :)

-- | Gives every field of the form its label, looked up by its path among the labels of the form's PDF as
-- 'Text.FDF.PDF.fieldLabels' extracts them.  The label text is split as 'fieldLabelOf' describes.  A field of
-- several options is labelled with the text its options share, or with the first option's text minus the option
-- itself where only the first option carries it, and its 'choices' are the texts of the options proper.
formLabels :: Rank2.Traversable form => [Text.FDF.Field] -> form FieldConst -> form FieldLabel
formLabels pdfLabels = runIdentity . Rank2.traverse (Identity . fieldLabel labels)
  where labels = Map.fromList [(path, (ownLabel field, leafLabels field))
                               | (path, field) <- concatMap (nodes []) pdfLabels]
        nodes path field = (path', field) : case field
                                                 of Text.FDF.Field _ (Children kids) -> concatMap (nodes path') kids
                                                    _ -> []
          where path' = path ++ [Text.FDF.name field]
        ownLabel field = case field
                            of Text.FDF.Field _ (FieldValue text) -> normalise text
                               _ -> Nothing
        leafLabels field = case field
                              of Text.FDF.Field _ (Children kids) -> concatMap leafLabels kids
                                 _ -> [ownLabel field]
        -- the label of the node at the path, or of its only child if it has none of its own
        labelled path = case Map.lookup path labels
                           of Just (own, [single]) -> own <|> single
                              Just (own, _) -> own
                              Nothing -> Nothing
        fieldLabel :: Map [Text] (Maybe Text, [Maybe Text]) -> FieldConst a -> FieldLabel a
        fieldLabel _ NoField = NoLabel
        fieldLabel table Field{path, entry} = case entry of
           Constant _ entry' -> fieldLabel table Field{path, entry = entry'}
           RadioButtons start step leaf values -> splitChoices
              [labelled $ map addIndex path ++ [leaf <> "[" <> Text.pack (show $ start + i*step) <> "]"]
              | i <- [0 .. length values - 1]]
           RadioButton{} -> let group = map addIndex path
                            in case Map.lookup group table
                                 of Just (_, kids@(_ : _)) -> splitChoices kids
                                    _ -> maybe noLabel (`fieldLabelOf` []) (labelled group)
           Switch yes no leaf -> splitChoices [labelled $ addIndex <$> (path ++ [option, leaf]) | option <- [yes, no]]
           Switch' leaf -> splitChoices
              [labelled $ map addIndex path ++ [leaf <> "[" <> Text.pack (show i) <> "]"] | i <- [0 :: Int, 1]]
           _ -> maybe noLabel (`fieldLabelOf` []) (labelled $ map addIndex path)
        normalise text = let text' = withoutInstance $ Text.unwords $ Text.words text
                         in if Text.null text' then Nothing else Just text'
        noLabel = FieldLabel [] Nothing []

-- | The label of a field from the whole text of its label and the texts of its options.  The label text starts with
-- the numbers of the lines the form prints beside the field, as in @Line 10100. Line 1.@, possibly after a heading
-- sentence like @Foreign property.@ or @Part 3b.@, which stays with the text: the line numbers go to 'lineNumbers'
-- and the rest to 'label'.  An option's text loses its final period.
fieldLabelOf :: Text -> [Text] -> FieldLabel a
fieldLabelOf question answers = FieldLabel{lineNumbers, label, choices}
  where (lineNumbers, rest) = lineNumbersOf question
        text = Text.unwords rest
        label | Text.null text = Nothing
              | otherwise = Just text
        choices | all Text.null answers = []
                | otherwise = map (Text.dropWhileEnd (== '.')) answers

-- | The label of a field of several options, split as 'formLabels' describes, given the labels of the options
splitChoices :: [Maybe Text] -> FieldLabel a
splitChoices options = case sentences of
   [] -> FieldLabel [] Nothing []
   first : others
      -- only the first option carries the question, in all but its last sentence
      | null common, all ((== 1) . length) others, (question, [answer]) <- splitAt (length first - 1) first
      -> fieldLabelOf (Text.unwords question) (answer : [sentence | [sentence] <- others])
      -- the options share only the section heading, so each of them carries the question
      | [_] <- common, all ((>= 2) . length) rest -> fieldLabelOf (Text.unwords $ init first) (map last sentences)
      | not (null common) -> fieldLabelOf (Text.unwords common) (map Text.unwords rest)
      | otherwise -> fieldLabelOf (Text.unwords first) (map Text.unwords sentences)
   where sentences = filter (not . null) $ map (filter (not . Text.null) . sentencesOf . fromMaybe "") options
         common = commonPrefix sentences
         rest = map (drop $ length common) sentences

-- | The line numbers the given text starts with, after at most one heading sentence of at most five words, and
-- the sentences that follow them.  A line number is @Line@, @Amount@, or @Box@ followed by a number or a letter,
-- as @Line 10100.@ or @Amount B.@, or a lone letter as in @Elections Canada. A. Do you have Canadian citizenship?@
lineNumbersOf :: Text -> ([Text], [Text])
lineNumbersOf = go [] False . sentencesOf
  where go numbers _ [] = (reverse numbers, [])
        go numbers skipped (sentence : rest)
          | Just number <- lineNumber sentence = go (number : numbers) skipped rest
          | null numbers, not skipped, length (Text.words sentence) <= 5 =
               let (numbers', remaining) = go numbers True rest in (numbers', sentence : remaining)
          | otherwise = (reverse numbers, sentence : rest)
        lineNumber sentence = case Text.words sentence of
           [prefix, identifier] | prefix `elem` ["Line", "Amount", "Box"] -> identifierOf identifier
           [letter] | Text.length letter == 2 -> identifierOf letter
           _ -> Nothing
        identifierOf identifier = do
           identifier' <- Text.stripSuffix "." identifier
           if Text.all isDigit identifier'
              || Text.length identifier' == 1 && Text.all isUpper identifier' then Just identifier' else Nothing

-- | Drops the @Instance N.@ that Acrobat appends to the tooltip of a field that shares its tooltip with another
withoutInstance :: Text -> Text
withoutInstance text
  | last' : "Instance" : before <- reverse $ Text.words text,
    Just digits <- Text.stripSuffix "." last', not $ Text.null digits, Text.all isDigit digits
  = Text.unwords $ reverse before
  | otherwise = text

commonPrefix :: Eq a => [[a]] -> [a]
commonPrefix [] = []
commonPrefix (first : rest) = foldl common first rest
  where common a b = map fst $ takeWhile (uncurry (==)) $ zip a b

-- | The sentences of a text, each ending where a period, a question mark, or an exclamation mark is followed by
-- whitespace and an uppercase letter, a digit, or a quotation mark
sentencesOf :: Text -> [Text]
sentencesOf = filter (not . Text.null) . map Text.strip . go ""
  where go acc text = case Text.uncons rest of
           Nothing -> [acc <> before]
           Just (terminator, after)
             | endsSentence after -> (acc <> before <> Text.singleton terminator) : go "" after
             | otherwise -> go (acc <> before <> Text.singleton terminator) after
          where (before, rest) = Text.break (`elem` (".?!" :: String)) text
        endsSentence after = case Text.uncons $ Text.stripStart after
                                of Nothing -> True
                                   Just (c, _) -> isUpper c || isDigit c || c `elem` ("\"'" :: String)

-- | Given a form's field paths and a function that modifies a form with optional field values, try to update an
-- 'FDF' with the form. Fail if any of the field paths can't be found in the form.
mapForm :: (Rank2.Apply form, Rank2.Traversable form)
        => form FieldConst -> (form Maybe -> form Maybe) -> FDF -> Either String FDF
mapForm fields f fdf = load fields fdf >>= store fields fdf . f

-- | Given the field paths of multiple forms with path heads distinguishing among the forms, and a function that
-- modifies a collection of forms with optional field values, try to update 'FDFs' of the forms. Fail if any of the
-- field paths can't be found in the forms.
mapForms :: (Rank2.Apply form, Rank2.Traversable form, Ord a, Read a, Show a)
         => form FieldConst -> (form Maybe -> form Maybe) -> FDFs a -> Either String (FDFs a)
mapForms fields f fdfs = loadAll fields fdfs >>= storeAll fields fdfs . f

-- | Given two forms' field paths and a function that modifies both forms with optional field values, try to update
-- two 'FDF's with the forms. Fail if any of the field paths can't be found in the forms.
mapForm2 :: (Rank2.Apply form1, Rank2.Apply form2, Rank2.Traversable form1, Rank2.Traversable form2)
         => (form1 FieldConst, form2 FieldConst)
         -> ((form1 Maybe, form2 Maybe) -> (form1 Maybe, form2 Maybe))
         -> (FDF, FDF)
         -> Either String (FDF, FDF)
mapForm2 fields f fdfs = bisequence (biliftA2 load load fields fdfs) >>= bisequence . biliftA3 store store fields fdfs . f

-- | Try to load all 'FDFs' into a form with optional values using the given field paths.
loadAll :: forall form a. (Rank2.Apply form, Rank2.Traversable form, Ord a, Read a, Show a)
        => form FieldConst -> FDFs a -> Either String (form Maybe)
loadAll fields fdfs = fromPresentFieldMap $ Map.foldMapWithKey addPrefix fdfs
  where fromPresentFieldMap :: Map [Text] Text -> Either String (form Maybe)
        fillPresent :: Map [Text] Text -> FieldConst v -> Either String (Maybe v)
        fromPresentFieldMap m = Rank2.traverse (fillPresent m) fields
        fillPresent m f@Field {path = root : _}
          | Just k <- readMaybe (Text.unpack root), Map.member k fdfs = fill m f
        fillPresent _ _ = Right Nothing
        addPrefix k = foldMapWithKey (Map.singleton . (Text.pack (show k) <> "[0]" :))

-- | Try to load an 'FDF' into a form with optional values using the given field paths.
load :: (Rank2.Apply form, Rank2.Traversable form) => form FieldConst -> FDF -> Either String (form Maybe)
load fields = fromFieldMap fields . foldMapWithKey Map.singleton

-- | Try to store a form with optional values into the given map of 'FDFs' according to given field paths. The heads
-- of the paths correspond to the map keys. Fail if any of the 'FDF's doesn't contain a field path, but ignore the
-- path heads not present among the keys of 'FDFs'.
storeAll :: (Rank2.Apply form, Rank2.Foldable form, Ord a, Show a)
         => form FieldConst -> FDFs a -> form Maybe -> Either String (FDFs a)
storeAll fields = flip (updateAll fields)

-- | Try to store a form with optional values into the given 'FDF' according to given field paths. Fail if the 'FDF'
-- doesn't contain a field path.
store :: (Rank2.Apply form, Rank2.Foldable form) => form FieldConst -> FDF -> form Maybe -> Either String FDF
store fields = flip (update fields)

-- | Try to update the given map of 'FDFs' from the form with optional values according to given field paths. The
-- heads of the paths correspond to the map keys. Fail if any of the 'FDF's doesn't contain a field path, but ignore
-- the path heads not present among the keys of 'FDFs'.
updateAll :: (Rank2.Apply form, Rank2.Foldable form, Ord a, Show a)
          => form FieldConst -> form Maybe -> FDFs a -> Either String (FDFs a)
updateAll formFields formValues = case toFieldMap formFields formValues of
  Left err -> const (Left err)
  Right m -> Right . Map.mapWithKey (\k-> mapWithKey (updateKeyFrom m . (Text.pack (show k) <> "[0]" :)))

-- | Try to update the given 'FDF' from the form with optional values according to given form field paths. Fail if
-- the 'FDF' doesn't contain a field path.
update :: (Rank2.Apply form, Rank2.Foldable form) => form FieldConst -> form Maybe -> FDF -> Either String FDF
update formFields formValues = case toFieldMap formFields formValues of
  Left err -> const (Left err)
  Right m -> Right . mapWithKey (updateKeyFrom m)

updateKeyFrom :: Map [Text] Text -> [Text] -> Text -> Text
updateKeyFrom m k v = Map.findWithDefault v k m

toFieldMap :: (Rank2.Apply form, Rank2.Foldable form) => form FieldConst -> form Maybe -> Either String (Map [Text] Text)
toFieldMap fields = sequenceA
                    . Rank2.foldMap (foldMap (uncurry Map.singleton) . getConst)
                    . textualFields fields

textualFields :: (Rank2.Apply form, Rank2.Foldable form)
              => form FieldConst -> form Maybe -> form (Const (Maybe ([Text], Either String Text)))
textualFields = Rank2.liftA2 pairKey
  where pairKey :: FieldConst a -> Maybe a -> Const (Maybe ([Text], Either String Text)) a
        pairKey Field {path, entry = RadioButtons start step leaf values} (Just v)
          | Just i <- elemIndex v values
          = Const $ Just (map addIndex path ++ [leaf <> "[" <> Text.pack (show $ start + i*step) <> "]"],
                          Right $ Text.pack $ show $ succ i)
          | otherwise = Const $ Just (path, Left ("Missing enum value " <> show v))
        pairKey Field {path, entry = Switch yes no leaf} (Just v) =
          Const $ Just (addIndex <$> (path ++ [if v then yes else no, leaf]), Right $ if v then "1" else "2")
        pairKey Field {path, entry = Switch' leaf} (Just True) = Const $ Just (addIndex <$> (path ++ [leaf]), Right "1")
        pairKey Field {path, entry = Switch' leaf} (Just False) =
          Const $ Just (map addIndex path ++ [leaf <> "[1]"], Right "1")
        pairKey Field {path, entry = Constant c _} (Just v)
          | c == v = Const Nothing
          | otherwise = Const $ Just (path, Left ("Trying to replace constant field " ++ show (path, c) ++ " with " ++ show v))
        pairKey Field {path, entry} v = Const $ Just (addIndex <$> path, maybe (Right "") (fromEntry entry) v)
        pairKey NoField _ = Const Nothing
        fromEntry :: Entry a -> a -> Either String Text
        fromEntry (Constant c e) _ = fromEntry e c
        fromEntry Textual v = Right v
        fromEntry Date v = Right $ Text.pack $ formatTime defaultTimeLocale "%Y%m%d" v
        fromEntry ShortDate v = Right $ Text.pack $ formatTime defaultTimeLocale "%m%d" v
        fromEntry Checkbox True = Right "Yes"
        fromEntry Checkbox False = Right "No"
        fromEntry e@(RadioButton values) v = case elemIndex v values
                                             of Just i -> Right $ Text.pack $ show $ i+1
                                                Nothing -> Left (show e <> " doesn't allow value " <> show v)
        fromEntry Amount v = Right $ Text.pack (show v)
        fromEntry Percent v = Right $ dropInsignificantZeros (Text.pack $ show (fromRational $ v * 100 :: Centi)) <> "%"
          where dropInsignificantZeros = Text.dropWhileEnd (== '.') . Text.dropWhileEnd (== '0')
        fromEntry Count v = Right $ Text.pack (show v)
        fromEntry Year v = Right $ Text.pack (show v)
        fromEntry Month v = Right $ Text.pack (show v)
        fromEntry Province v = Right $ Text.pack (show v)

fromFieldMap :: Rank2.Traversable form => form FieldConst -> Map [Text] Text -> Either String (form Maybe)
fromFieldMap fieldForm fieldMap = Rank2.traverse (fill fieldMap) fieldForm

fill :: forall a. Map [Text] Text -> FieldConst a -> Either String (Maybe a)
fill _ NoField = Right Nothing
fill fieldValues Field {path, entry}
  | Just v <- Map.lookup path fieldValues = toEntry entry v
  | Just v <- Map.lookup (addIndex <$> path) fieldValues = toEntry entry v
  | RadioButtons start step leaf values <- entry,
    alts <- [ (Map.lookup (map addIndex path <> [leaf <> "[" <> Text.pack (show $ start + i*step) <> "]"]) fieldValues,
               v)
            | (i, v) <- zip [0 ..] values ]
  = if null alts then Left ("No radio buttons on path " <> show path)
    else Right $ snd <$> find (any (`notElem` ["", "Off"]) . fst) (alts :: [(Maybe Text, a)])
  | Switch yes no leaf <- entry,
    Just yesValue <- Map.lookup (addIndex <$> (path <> [yes, leaf])) fieldValues,
    Just noValue <- Map.lookup (addIndex <$> (path <> [no, leaf])) fieldValues
  = if yesValue `elem` ["", "Off"] && noValue `elem` ["", "Off"] then Right Nothing
    else if yesValue == "1" && noValue `elem` ["", "Off"] then Right (Just True)
    else if yesValue `elem` ["", "Off"] && noValue `elem` ["1", "2"] then Right (Just False)
    else Left ("Can't figure out the checkbox at " <> show (path, entry, yesValue, noValue))
  | Switch' leaf <- entry,
    Just yesValue <- Map.lookup (map addIndex path <> [leaf <> "[0]"]) fieldValues,
    Just noValue <- Map.lookup (map addIndex path <> [leaf <> "[1]"]) fieldValues
  = if yesValue `elem` ["", "Off"] && noValue `elem` ["", "Off"] then Right Nothing
    else if yesValue == "1" && noValue `elem` ["", "Off"] then Right (Just True)
    else if yesValue `elem` ["", "Off"] && noValue `elem` ["1", "2"] then Right (Just False)
    else Left ("Can't figure out the checkbox at " <> show (path, entry, yesValue, noValue))
  | otherwise = Left ("Unknown field path " ++ show path ++ " between "
                       ++ show (Map.lookupLT (addIndex <$> path) fieldValues,
                                Map.lookupGT (addIndex <$> path) fieldValues))

toEntry :: Entry a -> Text -> Either String (Maybe a)
toEntry _ v | Text.null v = Right Nothing
toEntry (Constant expected entry) v = do
  e <- toEntry entry v
  if e == Just expected
    then pure e
    else Left ("Expected " <> show expected <> ", got " <> show (v, e))
toEntry Count v = bimap (<> " for the count of " <> show v) Just $ readEither $ Text.unpack v
toEntry Date v = bimap (<> " for date " <> show v) Just $ parseTimeM False defaultTimeLocale "%Y%m%d" $ Text.unpack v
toEntry ShortDate v = bimap (<> " for date " <> show v) Just $ parseTimeM False defaultTimeLocale "%Y%m%d"
                      $ show taxYear <> Text.unpack v
toEntry Month v = bimap (<> " for month " <> show v) Just $ readEither $ Text.unpack v
toEntry Year v = bimap (<> " for year " <> show v) Just $ readEither $ Text.unpack v
toEntry Province v = bimap (<> " for province code " <> show v) Just $ readEither $ Text.unpack v
toEntry Textual v = Right $ Just v
toEntry Amount v = bimap (<> " for the amount of " <> show v) Just $ readEither $ dropCommas $ Text.unpack v
  where dropCommas num
          | (wholePart, pointyPart@('.' : decimals)) <- span (/= '.') num,
            length decimals == 2,
            all isDigit decimals
          = filter (/= ',') wholePart <> pointyPart
          | (suffix, ',':_) <- span (/= ',') (reverse num), length suffix > 2 = filter (/= ',') num
          | otherwise = num
toEntry Percent v
  | Just v' <- stripSuffix "%" (Text.dropWhileEnd isSpace v),
    (wholePart, pointyPart) <- span (/= '.') $ Text.unpack v',
    Right whole <- fromInteger <$> readEither wholePart,
    Right decimal <- case takeWhile (not . isSpace) pointyPart
                     of '.' : decimals -> (/ 10 ^ length decimals) . fromInteger <$> readEither decimals
                        "" -> Right 0
                        _ -> Left ("Bad decimals: " <> show v')
  = Right $ Just ((whole + decimal) / 100)
  | otherwise = Left ("Bad percentage value: " <> show v)
toEntry Checkbox "Yes" = Right $ Just True
toEntry Checkbox "No" = Right $ Just False
toEntry Checkbox "Off" = Right $ Just False
toEntry Checkbox "1" = Right $ Just True
toEntry Checkbox v = Left ("Bad checkbox value: " <> show v)
toEntry e@(RadioButton values) v
  | Right (n, "") <- decimal v, n > 0, x:_ <- drop (n - 1) values = Right $ Just x
  | otherwise = Left ("Bad radio button value: " <> show (e, v))
toEntry e@RadioButtons{} v = Left (show (e, v))
toEntry e@Switch{} v = Left (show (e, v))
toEntry e@Switch'{} v = Left (show (e, v))

addIndex :: Text -> Text
addIndex key
  | "]" `Text.isSuffixOf` key = key
  | otherwise = key <> "[0]"

instance MonadFail (Either String) where
  fail = Left
