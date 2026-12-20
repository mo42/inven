{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- | The inventory database: an SQLite file @inven.db@ plus @photos@ and
@invoices@ directories, all in the data directory.

Every operation opens its own connection, so the command line and a
running @inven serve@ can use the same inventory at the same time; SQLite
serializes the writes.
-}
module Store
  ( Store
  , storeDir
  , photosDir
  , invoicesDir
  , openStore
  , listItems
  , getItem
  , insertItem
  , updateItem
  , ListField (..)
  , renameValue
  , deleteItem
  , consumeItem
  , pruneItems
  , replaceItems
  , storePhoto
  , removeItemPhoto
  , isPhotoFileName
  , storeInvoice
  , removeItemInvoice
  , isInvoiceFileName
  )
where

import Control.Exception (throwIO)
import Control.Monad (filterM, forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.Char (isDigit, toLower)
import Data.List (nubBy, (\\))
import Data.Maybe (listToMaybe, mapMaybe)
import Data.String (fromString)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite.Simple
import Database.SQLite.Simple.ToField (toField)
import Item
import System.Directory
import System.FilePath (splitExtension, (</>))
import System.IO (hPutStrLn, stderr)

-- | Handle to the inventory in a data directory.
newtype Store = Store {storeDir :: FilePath}

photosDir :: Store -> FilePath
photosDir st = storeDir st </> "photos"

invoicesDir :: Store -> FilePath
invoicesDir st = storeDir st </> "invoices"

dbPath :: Store -> FilePath
dbPath st = storeDir st </> "inven.db"

{- | Open (and if needed create or upgrade) the inventory in the given data
directory. An @inventory.yml@ from inven 1.0 is imported once and then
renamed to @inventory.yml.imported@.
-}
openStore :: FilePath -> IO Store
openStore dir = do
  let st = Store dir
  createDirectoryIfMissing True (photosDir st)
  createDirectoryIfMissing True (invoicesDir st)
  withConn st migrate
  importLegacyYaml st
  return st

withConn :: Store -> (Connection -> IO a) -> IO a
withConn st action = withConnection (dbPath st) $ \conn -> do
  -- Wait for a concurrent writer (e.g. the CLI while the server runs).
  execute_ conn "PRAGMA busy_timeout = 5000"
  action conn

-- Schema -------------------------------------------------------------------

{- | Schema versions; the database's @user_version@ says how many have been
applied. Only ever append to this list.
-}
migrations :: [[Query]]
migrations =
  [
    [ "CREATE TABLE items\
      \ ( id INTEGER PRIMARY KEY AUTOINCREMENT\
      \ , description TEXT NOT NULL\
      \ , value REAL\
      \ , price REAL\
      \ , date TEXT NOT NULL\
      \ , quantity INTEGER NOT NULL DEFAULT 1\
      \ , category TEXT\
      \ , container TEXT\
      \ , location TEXT\
      \ , expiry TEXT\
      \ , photo TEXT\
      \ )"
    ]
  , ["ALTER TABLE items ADD COLUMN invoice TEXT"]
  ]

migrate :: Connection -> IO ()
migrate conn = withImmediateTransaction conn $ do
  [Only version] <- query_ conn "PRAGMA user_version"
  when (version > length migrations) $
    throwIO $
      userError $
        "The inventory database was created by a newer version of inven (schema "
          ++ show version
          ++ "). Please upgrade inven."
  forM_ (drop version (zip [1 :: Int ..] migrations)) $ \(n, statements) -> do
    mapM_ (execute_ conn) statements
    execute_ conn (fromString $ "PRAGMA user_version = " ++ show n)

-- Items --------------------------------------------------------------------

columns :: Query
columns = "id, description, value, price, date, quantity, category, container, location, expiry, photo, invoice"

instance FromRow Item where
  fromRow =
    Item
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

-- | All columns but the ID, in the order of 'columns'.
itemFields :: Item -> [SQLData]
itemFields item =
  [ toField (description item)
  , toField (value item)
  , toField (price item)
  , toField (date item)
  , toField (quantity item)
  , toField (category item)
  , toField (container item)
  , toField (location item)
  , toField (expiry item)
  , toField (photo item)
  , toField (invoice item)
  ]

listItems :: Store -> IO [Item]
listItems st = withConn st $ \conn ->
  query_ conn ("SELECT " <> columns <> " FROM items ORDER BY id")

getItem :: Store -> ItemId -> IO (Maybe Item)
getItem st i = withConn st $ \conn -> getItemWith conn i

getItemWith :: Connection -> ItemId -> IO (Maybe Item)
getItemWith conn i =
  listToMaybe <$> query conn ("SELECT " <> columns <> " FROM items WHERE id = ?") (Only i)

{- | Add an item and return its new ID (the 'itemId' passed in is ignored).
IDs are never reused, even after the newest item is deleted.
-}
insertItem :: Store -> Item -> IO ItemId
insertItem st item = withConn st $ \conn -> do
  execute
    conn
    "INSERT INTO items (description, value, price, date, quantity, category, container, location, expiry, photo, invoice)\
    \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (itemFields item)
  fromIntegral <$> lastInsertRowId conn

insertWithId :: Connection -> Item -> IO ()
insertWithId conn item =
  execute
    conn
    ("INSERT INTO items (" <> columns <> ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)")
    (toField (itemId item) : itemFields item)

-- | Overwrite the item with the same ID. False if there is no such item.
updateItem :: Store -> Item -> IO Bool
updateItem st item = withConn st $ \conn -> do
  execute
    conn
    "UPDATE items SET description = ?, value = ?, price = ?, date = ?, quantity = ?,\
    \ category = ?, container = ?, location = ?, expiry = ?, photo = ?, invoice = ? WHERE id = ?"
    (itemFields item ++ [toField (itemId item)])
  (> 0) <$> changes conn

-- | The fields that hold several comma-separated values.
data ListField = CategoryField | ContainerField | LocationField
  deriving (Show, Eq)

{- | Rename a value of a field in all items, ignoring case; returns how many
items had it. An item that has the new value already keeps it only once.
-}
renameValue :: Store -> ListField -> T.Text -> T.Text -> IO Int
renameValue st listField from to = withConn st $ \conn -> withImmediateTransaction conn $ do
  rows <- query_ conn ("SELECT id, " <> column <> " FROM items WHERE " <> column <> " IS NOT NULL")
  let renamed = [(new, i) | (i, old) <- rows, Just new <- [rename old]]
  executeMany conn ("UPDATE items SET " <> column <> " = ? WHERE id = ?") (renamed :: [(T.Text, ItemId)])
  return (length renamed)
 where
  column = case listField of
    CategoryField -> "category"
    ContainerField -> "container"
    LocationField -> "location"
  sameAs a b = T.toLower a == T.toLower b
  rename old
    | any (sameAs from) vals = Just $ T.intercalate ", " $ nubBy sameAs $ map new vals
    | otherwise = Nothing
   where
    vals = filter (not . T.null) $ map T.strip $ T.splitOn "," old
    new val = if sameAs from val || sameAs to val then to else val

-- | Delete an item with its photo and invoice. False if there is no such item.
deleteItem :: Store -> ItemId -> IO Bool
deleteItem st i = do
  removed <- withConn st $ \conn -> withImmediateTransaction conn $ do
    item <- getItemWith conn i
    execute conn "DELETE FROM items WHERE id = ?" (Only i)
    return item
  mapM_ (removeItemFiles st) removed
  return (not (null removed))

-- | Use up one piece of an item; returns the remaining quantity.
consumeItem :: Store -> ItemId -> IO (Maybe Int)
consumeItem st i = withConn st $ \conn -> withImmediateTransaction conn $ do
  execute conn "UPDATE items SET quantity = max(0, quantity - 1) WHERE id = ?" (Only i)
  fmap quantity <$> getItemWith conn i

-- | Delete all items with quantity zero; returns how many were deleted.
pruneItems :: Store -> IO Int
pruneItems st = do
  pruned <- withConn st $ \conn -> withImmediateTransaction conn $ do
    rows <- query_ conn ("SELECT " <> columns <> " FROM items WHERE quantity = 0")
    execute_ conn "DELETE FROM items WHERE quantity = 0"
    return rows
  mapM_ (removeItemFiles st) pruned
  return (length pruned)

{- | Replace the whole inventory, keeping the given IDs (used by @inven edit@).
Photos and invoices that no item has any more are deleted.
-}
replaceItems :: Store -> [Item] -> IO ()
replaceItems st items = do
  before <- listItems st
  withConn st $ \conn -> withImmediateTransaction conn $ do
    execute_ conn "DELETE FROM items"
    mapM_ (insertWithId conn) items
  mapM_ (removeFile' st PhotoFile) (mapMaybe photo before \\ mapMaybe photo items)
  mapM_ (removeFile' st InvoiceFile) (mapMaybe invoice before \\ mapMaybe invoice items)

-- Photos and invoices -----------------------------------------------------

-- | The kinds of files an item can have, each in its own directory.
data FileKind = PhotoFile | InvoiceFile
  deriving (Eq)

kindDir :: Store -> FileKind -> FilePath
kindDir st PhotoFile = photosDir st
kindDir st InvoiceFile = invoicesDir st

kindExtensions :: FileKind -> [String]
kindExtensions PhotoFile = photoExtensions
kindExtensions InvoiceFile = [".pdf"]

kindColumn :: FileKind -> Query
kindColumn PhotoFile = "photo"
kindColumn InvoiceFile = "invoice"

kindField :: FileKind -> Item -> Maybe FilePath
kindField PhotoFile = photo
kindField InvoiceFile = invoice

{- | File names are generated by 'storeFile': @<id>-<time>.<ext>@ (or
@<id>.<ext>@ for photos from inven 1.0). Nothing else in the photos and
invoices directories is served.
-}
isFileName :: FileKind -> FilePath -> Bool
isFileName kind name =
  case splitExtension name of
    (base@(first : _), ext) ->
      isDigit first
        && all (\c -> isDigit c || c == '-') base
        && map toLower ext `elem` kindExtensions kind
    _ -> False

isPhotoFileName, isInvoiceFileName :: FilePath -> Bool
isPhotoFileName = isFileName PhotoFile
isInvoiceFileName = isFileName InvoiceFile

{- | Save a photo for an item, replacing its previous photo. The extension
(e.g. @.jpg@) must be one of 'photoExtensions'. False if there is no such item.
-}
storePhoto :: Store -> ItemId -> String -> BS.ByteString -> IO Bool
storePhoto st = storeFile st PhotoFile

-- | Save the invoice (a PDF) of an item, replacing its previous one.
storeInvoice :: Store -> ItemId -> BS.ByteString -> IO Bool
storeInvoice st i = storeFile st InvoiceFile i ".pdf"

storeFile :: Store -> FileKind -> ItemId -> String -> BS.ByteString -> IO Bool
storeFile st kind i ext contents = do
  let ext' = map toLower ext
  unless (ext' `elem` kindExtensions kind) $
    throwIO $
      userError $
        "Unsupported file type " ++ show ext ++ "; use one of " ++ unwords (kindExtensions kind)
  stamp <- (round :: Double -> Integer) . realToFrac <$> getPOSIXTime
  -- The time stamp gives replaced files a new URL, so browsers do not show
  -- a cached old one.
  let name = show i ++ "-" ++ show stamp ++ ext'
  BS.writeFile (kindDir st kind </> name) contents
  old <- withConn st $ \conn -> withImmediateTransaction conn $ do
    item <- getItemWith conn i
    execute conn ("UPDATE items SET " <> kindColumn kind <> " = ? WHERE id = ?") (Just name, i)
    return item
  case old of
    Nothing -> removeFile' st kind name >> return False
    Just item -> do
      forM_ (kindField kind item) $ \oldName -> when (oldName /= name) (removeFile' st kind oldName)
      return True

-- | Remove an item's photo, if it has one.
removeItemPhoto :: Store -> ItemId -> IO ()
removeItemPhoto st = removeItemFile st PhotoFile

-- | Remove an item's invoice, if it has one.
removeItemInvoice :: Store -> ItemId -> IO ()
removeItemInvoice st = removeItemFile st InvoiceFile

removeItemFile :: Store -> FileKind -> ItemId -> IO ()
removeItemFile st kind i = do
  old <- withConn st $ \conn -> withImmediateTransaction conn $ do
    item <- getItemWith conn i
    execute conn ("UPDATE items SET " <> kindColumn kind <> " = NULL WHERE id = ?") (Only i)
    return (item >>= kindField kind)
  mapM_ (removeFile' st kind) old

-- | Delete the photo and invoice files of an item that is gone.
removeItemFiles :: Store -> Item -> IO ()
removeItemFiles st item =
  forM_ [PhotoFile, InvoiceFile] $ \kind -> mapM_ (removeFile' st kind) (kindField kind item)

removeFile' :: Store -> FileKind -> FilePath -> IO ()
removeFile' st kind name = when (isFileName kind name) $ do
  let path = kindDir st kind </> name
  exists <- doesFileExist path
  when exists (removeFile path)

-- Import from inven 1.0 ----------------------------------------------------

{- | inven 1.0 kept items in @inventory.yml@ and photos as @<id>.<ext>@ next
to it. Import them, keeping the IDs, if the database is still empty.
-}
importLegacyYaml :: Store -> IO ()
importLegacyYaml st = do
  let yamlPath = storeDir st </> "inventory.yml"
  exists <- doesFileExist yamlPath
  when exists $ do
    contents <- BS.readFile yamlPath
    items <- case decodeItemsYaml contents of
      Right items -> return items
      Left err ->
        throwIO $
          userError $
            "Could not import " ++ yamlPath ++ ":\n" ++ err ++ "\nFix the file and run inven again."
    imported <- withConn st $ \conn -> withImmediateTransaction conn $ do
      [Only count] <- query_ conn "SELECT count(*) FROM items"
      if (count :: Int) > 0
        then return Nothing
        else do
          withPhotos <- forM items $ \item -> do
            legacyPhoto <- findLegacyPhoto (itemId item)
            return item{photo = legacyPhoto}
          mapM_ (insertWithId conn) withPhotos
          return (Just withPhotos)
    case imported of
      Nothing ->
        hPutStrLn stderr $
          "Warning: ignoring " ++ yamlPath ++ " because the database already has items."
      Just items' -> do
        forM_ (mapMaybe photo items') $ \name ->
          renameFile (storeDir st </> name) (photosDir st </> name)
        renameFile yamlPath (yamlPath ++ ".imported")
        hPutStrLn stderr $
          "Imported "
            ++ show (length items')
            ++ " items from "
            ++ yamlPath
            ++ " into "
            ++ dbPath st
            ++ " (the old file is kept as inventory.yml.imported)."
 where
  findLegacyPhoto i = do
    let candidates = [show i ++ ext | ext <- photoExtensions]
    found <- filterM (\name -> doesFileExist (storeDir st </> name)) candidates
    return (listToMaybe found)
