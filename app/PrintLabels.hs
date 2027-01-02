{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Prints a record of field labels as its Haskell source, for the generator of the /FieldLabels/ modules

module PrintLabels (printer) where

import Data.List (intersperse)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy.Builder (Builder)
import Data.Text.Lazy.Builder qualified as Builder
import Language.Haskell.TH qualified as TH

import Tax.FDF (FieldLabel (FieldLabel, NoLabel))

-- | A printer of the record of labels shaped like the record of fields named: given the indentation level, it
-- produces the record literal with every field on its own line, nested records included:
-- @T1{\\n   page1 = Page1{\\n      identification = ...}}@
printer :: TH.Name -> TH.Q TH.Exp
printer fieldsName = do
   info <- TH.reify fieldsName
   case info of
      TH.VarI _ (TH.AppT (TH.ConT typeName) _) _ -> recordPrinter typeName
      _ -> fail (show fieldsName <> " is not a record of form fields")

recordPrinter :: TH.Name -> TH.Q TH.Exp
recordPrinter typeName = do
   (constructor, fields) <- recordFields typeName
   level <- TH.newName "level"
   value <- TH.newName "value"
   variables <- traverse (TH.newName . ('x' :) . show) [0 :: Int .. length fields - 1]
   let fieldPrinter :: TH.Name -> (TH.Name, FieldKind) -> TH.Q TH.Exp
       fieldPrinter x (name, kind) = mconcatQ [ind, TH.litE (TH.stringL (TH.nameBase name <> " = ")), field]
          where ind = TH.appE [| indent |] (TH.varE level)
                field = case kind of
                   Leaf -> TH.appE [| leafText |] (TH.varE x)
                   Nested nested -> recordPrinter nested >>= \sub ->
                      TH.appE (TH.appE (pure sub) (TH.appE [| succ |] (TH.varE level))) (TH.varE x)
       fieldPrinters = zipWith fieldPrinter variables fields :: [TH.Q TH.Exp]
       body = mconcatQ (TH.litE (TH.stringL (TH.nameBase constructor <> "{"))
                      : intersperse (TH.litE (TH.stringL ",")) fieldPrinters
                      <> [TH.litE (TH.stringL "}")])
   TH.lamE [TH.varP level, TH.varP value] $
      TH.caseE (TH.varE value) [TH.match (TH.conP constructor (map TH.varP variables)) (TH.normalB body) []]
  where mconcatQ = TH.appE [| mconcat |] . TH.listE

data FieldKind = Leaf | Nested TH.Name

-- | The constructor of a record type and its fields, each a leaf @line a@ or a nested record @sub line@
recordFields :: TH.Name -> TH.Q (TH.Name, [(TH.Name, FieldKind)])
recordFields typeName = do
   info <- TH.reify typeName
   case info of
      TH.TyConI (TH.DataD _ _ [binder] _ [TH.RecC constructor fields] _) ->
         let line = binderName binder
         in pure (constructor, [(name, kindOf line ty) | (name, _bang, ty) <- fields])
      _ -> fail ("Not a record type with one type parameter: " <> show typeName)
  where binderName (TH.PlainTV name _) = name
        binderName (TH.KindedTV name _ _) = name
        kindOf line ty = case ty of
           TH.AppT (TH.VarT parameter) _ | parameter == line -> Leaf
           TH.AppT (TH.ConT nested) (TH.VarT parameter) | parameter == line -> Nested nested
           _ -> error (show ty <> " is neither a field nor a nested record")

indent :: Int -> Builder
indent level = Builder.fromText $ '\n' `Text.cons` Text.replicate (3 * (level + 1)) " "

leafText :: FieldLabel a -> Builder
leafText NoLabel = "NoLabel"
leafText (FieldLabel lineNumbers label choices) =
   mconcat ["FieldLabel [", mconcat (intersperse ", " (literal <$> lineNumbers)), "] ",
            maybe "Nothing" (\l -> "(Just " <> literal l <> ")") label, " [",
            mconcat (intersperse ", " (literal <$> choices)), "]"]

literal :: Text -> Builder
literal = fromString . show
