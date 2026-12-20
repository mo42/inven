module Main (main) where

import Cli
import Control.Exception (IOException, SomeException, displayException, try)
import Control.Monad (forM_, mfilter)
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe)
import Item
import Store
import System.Directory (doesFileExist, removeFile)
import System.Environment
import System.Exit
import System.FilePath (takeExtension, (</>))
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process
import Text.Printf
import Web

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  parsedArgs <- getParsedArgs
  store <- getDataDir >>= openStore
  case parsedArgs of
    Add itemDesc itemDate itemQty itemValue itemPrice itemCategory itemContainer itemLocation itemExpiry photoPath -> do
      purchaseDay <- maybe getCurrentDay return itemDate
      newId <-
        insertItem store $
          Item 0 itemDesc itemValue itemPrice purchaseDay itemQty itemCategory itemContainer itemLocation itemExpiry Nothing Nothing
      forM_ photoPath (addPhoto store newId)
      printf "Added item %d.\n" newId
    Remove removeId -> do
      deleted <- deleteItem store removeId
      if deleted then return () else noSuchItem removeId
    Value -> do
      inventory <- listItems store
      printf "%.2f\n" (totalValue inventory)
    Count -> do
      inventory <- listItems store
      print (length inventory)
    Edit -> editInEditor store
    Consume consumeId -> do
      remaining <- consumeItem store consumeId
      maybe (noSuchItem consumeId) (printf "Remaining quantity: %d\n") remaining
    Prune -> do
      pruned <- pruneItems store
      printf "Pruned %d items with zero quantity.\n" pruned
    Show showId -> do
      found <- getItem store showId
      maybe (noSuchItem showId) (putStrLn . formatTable . pure) found
    Find regex -> do
      inventory <- listItems store
      putStrLn $ formatTable (findItemsByRegex regex inventory)
    Expired -> do
      today <- getCurrentDay
      inventory <- listItems store
      putStrLn $ formatTable (findExpiredItems today inventory)
    List -> do
      inventory <- listItems store
      putStrLn $ formatTable inventory
    Export -> do
      inventory <- listItems store
      BS.putStr (encodeItemsYaml inventory)
    Serve host port dev -> do
      password <- getPassword
      serveInventory host port password (if dev then Dev else Normal) store

{- | The password for the web app: from the file named by
@INVEN_PASSWORD_FILE@ (e.g. a Docker secret, so the password does not show
up in @docker inspect@ or the process list), else from @INVEN_PASSWORD@.
A password file that is set but unreadable or empty stops the program
instead of serving without a password.
-}
getPassword :: IO (Maybe String)
getPassword = do
  passwordFile <- mfilter (not . null) <$> lookupEnv "INVEN_PASSWORD_FILE"
  case passwordFile of
    Just path -> do
      result <- try (BS.unpack <$> BS.readFile path) -- raw bytes, as the browser sends them
      case result of
        Left err -> die $ "Cannot read INVEN_PASSWORD_FILE " ++ path ++ ": " ++ displayException (err :: IOException)
        Right contents -> case dropWhileEnd isSpace contents of
          "" -> die $ "INVEN_PASSWORD_FILE " ++ path ++ " is empty"
          pw -> return (Just pw)
    Nothing -> mfilter (not . null) <$> lookupEnv "INVEN_PASSWORD"

{- | Copy a photo file into the inventory. A problem with the photo is only a
warning, since the item itself has been added already.
-}
addPhoto :: Store -> Int -> FilePath -> IO ()
addPhoto store i path = do
  exists <- doesFileExist path
  if not exists
    then hPutStrLn stderr $ "Warning: photo " ++ path ++ " does not exist"
    else do
      result <- try (BS.readFile path >>= storePhoto store i (takeExtension path))
      case result of
        Left err -> hPutStrLn stderr $ "Warning: could not add photo: " ++ show (err :: IOException)
        Right _ -> return ()

-- | Let the user edit all items as YAML in $EDITOR and save the result.
editInEditor :: Store -> IO ()
editInEditor store = do
  let path = storeDir store </> "inventory-edit.yml"
  listItems store >>= BS.writeFile path . encodeItemsYaml
  editor <- fromMaybe "vi" <$> lookupEnv "EDITOR"
  (_, _, _, processHandle) <- createProcess (shell (editor ++ " " ++ shellQuote path))
  exitCode <- waitForProcess processHandle
  case exitCode of
    ExitFailure _ -> do
      hPutStrLn stderr "Could not open inventory in editor"
      exitFailure
    ExitSuccess -> do
      edited <- decodeItemsYaml <$> BS.readFile path
      case edited of
        Left err -> do
          hPutStrLn stderr $ "The edited inventory is not valid, nothing was changed:\n" ++ err
          hPutStrLn stderr $ "Your edits are kept in " ++ path
          exitFailure
        Right items -> do
          result <- try (replaceItems store items)
          case result of
            Left err -> do
              hPutStrLn stderr $
                "Could not save the edited inventory (e.g. two items with the same itemId), nothing was changed:\n"
                  ++ displayException (err :: SomeException)
              hPutStrLn stderr $ "Your edits are kept in " ++ path
              exitFailure
            Right () -> removeFile path

noSuchItem :: Int -> IO a
noSuchItem targetId = do
  hPutStrLn stderr $ "No item with ID " ++ show targetId
  exitFailure

-- | Quote a string for safe use as a single POSIX shell word.
shellQuote :: String -> String
shellQuote str = "'" ++ concatMap escape str ++ "'"
 where
  escape '\'' = "'\\''"
  escape c = [c]
