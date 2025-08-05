module Text.Pandoc.Extensions (module Text.Pandoc.Extensions) where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text

import Text.Pandoc
import Text.Pandoc.Builder

liftMeta :: (Map Text MetaValue -> Map Text MetaValue) -> Meta -> Meta
liftMeta f = Meta . f . unMeta

getMeta :: Text -> Pandoc -> Maybe MetaValue
getMeta k (Pandoc m _) = Map.lookup k $ unMeta m

ensureMeta :: (ToMetaValue b) => Text -> b -> Pandoc -> Pandoc
ensureMeta k v m =
  case getMeta k m of
    Just _ -> m
    Nothing -> setMeta k v m

inlinesToText :: Many Inline -> Text
inlinesToText = toPlaintext' . toList
  where
    coalesce [] = []
    coalesce (" " : " " : xs) = coalesce (" " : xs)
    coalesce (x : xs) = x : coalesce xs

    toPlaintext' = Text.concat . coalesce . fmap toPlaintext

    toPlaintext = \case
      Str s -> s
      Emph ils -> toPlaintext' ils
      Underline ils -> toPlaintext' ils
      Strong ils -> toPlaintext' ils
      Strikeout ils -> toPlaintext' ils
      Superscript _ -> ""
      Subscript _ -> ""
      SmallCaps ils -> toPlaintext' ils
      Quoted _ ils -> toPlaintext' ils
      Cite _ ils -> toPlaintext' ils
      Code _ s -> s
      Space -> " "
      SoftBreak -> " "
      LineBreak -> " "
      Math _ s -> s
      RawInline _ s -> s
      Link _ ils _ -> toPlaintext' ils
      Image{} -> ""
      Note _ -> ""
      Span _ ils -> toPlaintext' ils
