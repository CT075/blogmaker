{-# LANGUAGE QuasiQuotes #-}

module Main (main) where

import Prelude hiding (readFile)

import Control.Monad
import Data.Char
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.IO

import Path
import Path.IO
import Text.Pandoc
import Text.Pandoc.Extensions
import Text.Pandoc.Options

data Config = C
  { postsDir :: Path Abs Dir
  , assetsDir :: Path Abs Dir
  }

isMarkdown :: Path Abs File -> Bool
isMarkdown = maybe False ((== "md") . map toLower) . fileExtension

markdownExtensions :: Extensions
markdownExtensions =
  extensionsFromList
    [ Ext_backtick_code_blocks
    , Ext_strikeout
    , Ext_subscript
    , Ext_superscript
    , Ext_tex_math_dollars
    ]

readerOptions :: ReaderOptions
readerOptions = def{readerExtensions = markdownExtensions}

makeWriterOptions :: Template Text -> WriterOptions
makeWriterOptions template =
  def
    { writerHTMLMathMethod = MathJax defaultMathJaxURL
    , writerTemplate = Just template
    }

buildHtmlFromText :: (PandocMonad m) => Template Text -> Text -> m Text
buildHtmlFromText =
  (readMarkdown readerOptions >=>) . writeHtml5String . makeWriterOptions

main :: IO ()
main = do
  (_, files) <- _ -- listDir postsDir
  let posts = filter isMarkdown files
  forM_ files $ \file -> do
    contents <- readFile $ toFilePath file
    _
  _
