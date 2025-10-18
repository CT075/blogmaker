{-# LANGUAGE OverloadedRecordDot #-}

module Main (main) where

import Control.Arrow
import Control.Monad
import Control.Monad.IO.Class
import Data.Char
import Data.Functor.Identity
import Data.List (sortOn)
import Data.Maybe
import Data.Ord as Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Data.Time.Format
import GHC.Generics
import qualified System.Directory as System
import qualified System.FilePath as System

import Path
import Path.Extensions
import Path.IO

import Text.Pandoc
import Text.Pandoc.Builder hiding ((<>))
import Text.Pandoc.Extensions

import Options.Applicative (help, long, metavar, optional, strOption, (<**>))
import qualified Options.Applicative as Cli

import Toml (TomlCodec, (.=))
import qualified Toml

import Util

data Config = C
  { postsDir :: Path Abs Dir
  , postTemplate :: Path Abs File
  , postsPrefix :: Path Rel Dir
  , buildDir :: Path Abs Dir
  }

isMarkdown :: Path Abs File -> Bool
isMarkdown = maybe False ((== ".md") . map toLower) . fileExtension

markdownExtensions :: Extensions
markdownExtensions =
  extensionsFromList
    [ Ext_backtick_code_blocks
    , Ext_strikeout
    , Ext_subscript
    , Ext_superscript
    , Ext_tex_math_dollars
    , Ext_footnotes
    , Ext_yaml_metadata_block
    ]

readerOptions :: ReaderOptions
readerOptions = def{readerExtensions = markdownExtensions}

makeWriterOptions :: Template Text -> WriterOptions
makeWriterOptions template =
  def
    { writerHTMLMathMethod = MathJax defaultMathJaxURL
    , writerTemplate = Just template
    }

data Post = P
  { title :: Inlines
  , slug :: Text
  , date :: Text
  , contents :: Pandoc
  }

loadPost :: Path Abs File -> PandocIO Post
loadPost fp = do
  raw <-
    liftIO (Text.IO.readFile $ toFilePath fp) >>= readMarkdown readerOptions
  let title = readTitle raw
      slug = readSlug raw
  date <- readDate raw
  let contents = setMeta "slug" slug $ ensureMeta "title" title $ setMeta "date" date raw
  pure $ P title slug date contents
  where
    readSlug =
      getMeta "slug" >.> \case
        Just (MetaString s) -> s
        Just (MetaInlines [Str s]) -> s
        _ -> Text.pack $ toFilePath $ dropExtension $ filename fp

    readTitle =
      getMeta "title" >.> \case
        Just (MetaString s) -> str s
        Just (MetaInlines ms) -> fromList ms
        _ -> "[Untitled]"

    readDate =
      getMeta "date" >.> \case
        Just (MetaString s) -> pure s
        Just (MetaInlines [Str s]) -> pure s
        _ -> Text.pack . formatTime defaultTimeLocale "%F" <$> getCurrentTime

buildIndex :: Config -> [Post] -> Pandoc
buildIndex cfg =
  setTitle "The Uncommon Trajectory"
    . doc
    . bulletList
    . fmap formatEntry
    . sortOn (Down . date)
  where
    formatEntry :: Post -> Blocks
    formatEntry post =
      mconcat
        [ plain $
            link
              (Text.pack (toFilePath cfg.postsPrefix) <> post.slug)
              (inlinesToText post.title)
              post.title
        , plain (emph $ text $ "(" <> post.date <> ")")
        ]

writePost :: Config -> Template Text -> Post -> PandocIO ()
writePost cfg template post = do
  contents <- writeHtml5String (makeWriterOptions template) post.contents
  slug <- parseRelDir (Text.unpack post.slug)
  let dst = cfg.buildDir </> cfg.postsPrefix </> slug
  ensureDir dst
  liftIO $ Text.IO.writeFile (toFilePath $ dst </> indexDotHtml) contents

loadTemplate :: (PandocMonad m) => Path Abs File -> m (Template Text)
loadTemplate p' = do
  templateText <- getTemplate p
  runWithPartials $ do
    compileTemplate p templateText >>= \case
      Left msg -> error msg
      Right t -> pure t
  where
    p = toFilePath p'

runApp :: Config -> PandocIO ()
runApp cfg = do
  (_, files) <- listDir cfg.postsDir
  let postFiles = filter isMarkdown files
  template <- loadTemplate cfg.postTemplate
  posts <- mapM loadPost postFiles
  let index = buildIndex cfg posts
  ensureDir (cfg.buildDir </> cfg.postsPrefix)
  forM_ posts (writePost cfg template)
  let indexPath = cfg.buildDir </> indexDotHtml
  indexContents <- writeHtml5String (makeWriterOptions template) index
  liftIO $ Text.IO.writeFile (toFilePath indexPath) indexContents

indexDotHtml :: Path Rel File
indexDotHtml = [relfile|index.html|]

data Opts f = O
  { oPostsDir :: HKD f FilePath
  , oPostTemplate :: HKD f FilePath
  , oPostsPrefix :: HKD f FilePath
  , oBuildDir :: HKD f FilePath
  }
  deriving (Generic)

optCodec :: TomlCodec (Opts Identity)
optCodec =
  O
    <$> Toml.string "postsDir" .= oPostsDir
    <*> Toml.string "template" .= oPostTemplate
    <*> Toml.string "postPrefix" .= oPostsPrefix
    <*> Toml.string "buildDir" .= oBuildDir

data CliOpts = CO
  { cfg :: Opts Maybe
  , configFile :: Maybe FilePath
  }

optParser :: Cli.Parser (Opts Maybe)
optParser =
  O
    <$> optional
      ( strOption
          ( long "posts-dir" <> metavar "DIR" <> help "directory containing markdown posts"
          )
      )
    <*> optional
      ( strOption
          (long "template" <> metavar "FILE" <> help "pandoc html template to use")
      )
    <*> optional
      ( strOption
          ( long "prefix" <> metavar "DIR" <> help "subdirectory under which to store posts"
          )
      )
    <*> optional
      ( strOption
          ( long "build-dir" <> metavar "DIR" <> help "directory to write site files"
          )
      )

cliOptParser :: Cli.Parser CliOpts
cliOptParser =
  CO
    <$> optParser
    <*> optional
      ( strOption (long "config-path" <> metavar "FILE" <> help "configuration file")
      )

processOpts :: CliOpts -> IO Config
processOpts cliopts = do
  baseCfg <- Toml.decodeFile optCodec $ fromMaybe "config.toml" cliopts.configFile
  let cfg = overlay cliopts.cfg baseCfg
  postsDir <- System.canonicalizePath cfg.oPostsDir >>= parseAbsDir
  template <- System.canonicalizePath cfg.oPostTemplate >>= parseAbsFile
  prefix <- parseRelDir $ System.makeRelative "/" cfg.oPostsPrefix
  outDir <- System.canonicalizePath cfg.oBuildDir >>= parseAbsDir
  pure $ C postsDir template prefix outDir

main :: IO ()
main =
  Cli.execParser
    ( Cli.info
        (cliOptParser <**> Cli.helper)
        (Cli.fullDesc <> Cli.progDesc "a staticsite generator")
    )
    >>= processOpts
    >>= ((runIO >=> handleError) . runApp)
