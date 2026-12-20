{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

{- | Web assets compiled into the binary, so that @inven serve@ works no
matter where it is started from or installed to.
-}
module Assets (webAsset, devAsset, iconSprite) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (fromRight)
import Data.FileEmbed (embedDir, embedFile)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import System.FilePath (dropExtension, takeExtension)

{- | The Material Symbols icons from @vendor/icons/@ as an SVG sprite: one
@<symbol id="icon-NAME">@ per file, to be included once per page and used
with @<use href="#icon-NAME">@.
-}
iconSprite :: Text
iconSprite =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" hidden>"
    <> T.concat [symbol (T.pack (dropExtension file)) (decodeUtf8 svg) | (file, svg) <- icons, takeExtension file == ".svg"]
    <> "</svg>"
 where
  -- <svg ... viewBox="V"><path .../></svg> -> <symbol id="icon-NAME" viewBox="V"><path .../></symbol>
  symbol name svg =
    let viewBox = T.takeWhile (/= '"') (snd (T.breakOnEnd "viewBox=\"" svg))
        inner = fst (T.breakOnEnd "</svg>" (T.drop 1 (T.dropWhile (/= '>') svg)))
     in "<symbol id=\"icon-" <> name <> "\" viewBox=\"" <> viewBox <> "\">" <> T.dropEnd 6 inner <> "</symbol>"

icons :: [(FilePath, ByteString)]
icons = $(embedDir "vendor/icons")

-- | Content type and contents of the asset at the given URL path.
webAsset :: FilePath -> Maybe (Text, ByteString)
webAsset path = lookup path assets

{- | Like 'webAsset', but read from the current directory (the source
directory, for @inven serve --dev@), so changes show without rebuilding.
Falls back to the built-in file if it cannot be read. Only the paths of
built-in assets are read.
-}
devAsset :: FilePath -> IO (Maybe (Text, ByteString))
devAsset path = case webAsset path of
  Nothing -> return Nothing
  Just (contentType, builtIn) -> do
    fromDisk <- try (BS.readFile path) :: IO (Either IOException ByteString)
    return $ Just (contentType, fromRight builtIn fromDisk)

assets :: [(FilePath, (Text, ByteString))]
assets =
  [ ("style.css", ("text/css; charset=utf-8", $(embedFile "style.css")))
  , ("script.js", ("text/javascript; charset=utf-8", $(embedFile "script.js")))
  , ("sort.js", ("text/javascript; charset=utf-8", $(embedFile "sort.js")))
  , ("photo-editor.js", ("text/javascript; charset=utf-8", $(embedFile "photo-editor.js")))
  , ("item-fields.js", ("text/javascript; charset=utf-8", $(embedFile "item-fields.js")))
  , ("vendor/d3.min.js", ("text/javascript; charset=utf-8", $(embedFile "vendor/d3.min.js")))
  , ("vendor/parallel-plots.js", ("text/javascript; charset=utf-8", $(embedFile "vendor/parallel-plots.js")))
  , ("vendor/parallel-plots.css", ("text/css; charset=utf-8", $(embedFile "vendor/parallel-plots.css")))
  , ("vendor/cropper.min.js", ("text/javascript; charset=utf-8", $(embedFile "vendor/cropper.min.js")))
  , ("vendor/cropper.min.css", ("text/css; charset=utf-8", $(embedFile "vendor/cropper.min.css")))
  ]
