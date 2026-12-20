{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Inventory items, their YAML representation, and pure queries on them.
module Item
  ( ItemId
  , Item (..)
  , decodeItemsYaml
  , encodeItemsYaml
  , photoExtensions
  , getCurrentDay
  , parseDay
  , totalValue
  , findItemsByRegex
  , findExpiredItems
  , getDataDir
  , formatTable
  )
where

import qualified Data.ByteString.Char8 as DBS
import Data.Char (toLower)
import Data.Function (on)
import Data.List (elemIndex)
import Data.Maybe
import Data.Text (pack)
import Data.Time
import Data.Yaml
import Data.Yaml.Pretty
import GHC.Generics
import System.Environment (lookupEnv)
import System.Environment.XDG.BaseDir
import Text.Layout.Table
import Text.Printf
import Text.Regex.Posix

type ItemId = Int

data Item = Item
  { itemId :: ItemId
  , description :: String
  , value :: Maybe Double
  , price :: Maybe Double
  , date :: Day
  , quantity :: Int
  , category :: Maybe String
  , container :: Maybe String
  , location :: Maybe String
  , expiry :: Maybe Day
  , photo :: Maybe FilePath
  -- ^ file name in the photos directory
  , invoice :: Maybe FilePath
  -- ^ file name of the invoice (a PDF) in the invoices directory
  }
  deriving (Eq, Generic, Show)

instance ToJSON Item

instance FromJSON Item

getCurrentDay :: IO Day
getCurrentDay = utctDay <$> getCurrentTime

parseDay :: String -> Maybe Day
parseDay = parseTimeM True defaultTimeLocale "%Y-%m-%d"

{- | Directory holding the inventory and photos: @$INVEN_DATA_DIR@ if set,
otherwise the XDG data directory (usually @~/.local/share/inven@).
-}
getDataDir :: IO FilePath
getDataDir = do
  override <- lookupEnv "INVEN_DATA_DIR"
  case override of
    Just dir | not (null dir) -> return dir
    _ -> getUserDataDir "inven"

-- | Parse a YAML list of items, as written by 'encodeItemsYaml'.
decodeItemsYaml :: DBS.ByteString -> Either String [Item]
decodeItemsYaml = either (Left . prettyPrintParseException) Right . decodeEither'

{- | Items as YAML, with the keys in a useful order (used by @inven edit@,
@inven export@, and the import of the old @inventory.yml@ format).
-}
encodeItemsYaml :: [Item] -> DBS.ByteString
encodeItemsYaml = encodePretty opts
 where
  opts = setConfCompare (compare `on` fieldIndex) defConfig
  fieldIndex s = fromMaybe (length fields) $ s `elemIndex` fields
  fields =
    map
      pack
      [ "itemId"
      , "category"
      , "description"
      , "container"
      , "location"
      , "date"
      , "value"
      , "price"
      , "quantity"
      , "expiry"
      , "photo"
      ]

-- | File extensions accepted for item photos.
photoExtensions :: [String]
photoExtensions = [".jpg", ".jpeg", ".png", ".webp", ".gif"]

optItemValue :: Item -> Double
optItemValue Item{value = optVal, price = optPrice} = case optVal of
  Just val -> val
  Nothing -> fromMaybe 0.0 optPrice

totalItemValue :: Item -> Double
totalItemValue item = (\Item{quantity = q} -> fromIntegral q) item * optItemValue item

totalValue :: [Item] -> Double
totalValue inventory = sum $ map totalItemValue inventory

instance PrintfArg Day where
  formatArg day fmt
    | fmtChar fmt == 'D' = formatString (formatTime defaultTimeLocale "%Y-%m-%d" day) (fmt{fmtChar = 's'})
    | otherwise = error "Unsupported format specifier for type Day"

instance PrintfArg (Maybe String) where
  formatArg mayStr = formatString (fromMaybe "none" mayStr)

instance PrintfArg (Maybe Double) where
  formatArg mayDouble fmt
    | fmtChar fmt == 'F' = formatString (maybe "none" show mayDouble) (fmt{fmtChar = 's'})
    | otherwise = error "Unsupported format specifier for type Maybe Double"

headerLine :: [String]
headerLine = ["ID", "Category", "Description", "Purchased", "Value", "Price", "Quantity"]

itemLine :: Item -> [String]
itemLine item =
  [ printf "%d" $ itemId item
  , formatCategory item
  , description item
  , formatDate item
  , formatValue item
  , printf "%F" $ price item
  , printf "%d" $ quantity item
  ]

formatCategory :: Item -> String
formatCategory item = printf "%s" $ category item

formatDate :: Item -> String
formatDate item = printf "%D" $ date item

formatValue :: Item -> String
formatValue item = printf "%F" $ value item

formatTable :: [Item] -> String
formatTable items =
  gridString
    [ column expand right def def
    , column expand left def def
    , column (expandBetween 0 30) right def def
    , column expand right def def
    , column expand right def def
    , column expand right def def
    , column expand right def def
    ]
    $ headerLine : map itemLine items

matchCaseInsensitive :: String -> String -> Bool
matchCaseInsensitive s pat = map toLower s =~ map toLower pat

matchCaseInsensitiveMaybeString :: Maybe String -> String -> Bool
matchCaseInsensitiveMaybeString (Just s) pat = matchCaseInsensitive s pat
matchCaseInsensitiveMaybeString Nothing _ = False

matchExpression :: Item -> String -> Bool
matchExpression item pat = matchCaseInsensitive (description item) pat || matchCaseInsensitiveMaybeString (category item) pat

findItemsByRegex :: String -> ([Item] -> [Item])
findItemsByRegex pat = filter (`matchExpression` pat)

findExpiredItems :: Day -> [Item] -> [Item]
findExpiredItems today = filter (maybe False (<= today) . expiry)
