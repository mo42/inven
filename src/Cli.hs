-- | Command line interface: subcommands and their options.
module Cli
  ( Command (..)
  , getParsedArgs
  )
where

import Data.Time (Day)
import Item (ItemId, parseDay)
import Options.Applicative

data Command
  = Add String (Maybe Day) Int (Maybe Double) (Maybe Double) (Maybe String) (Maybe String) (Maybe String) (Maybe Day) (Maybe FilePath)
  | Remove ItemId
  | Value
  | Count
  | Consume ItemId
  | Prune
  | Edit
  | Show ItemId
  | Find String
  | Expired
  | List
  | Export
  | Serve String Int Bool

addParser :: Parser Command
addParser =
  Add
    <$> strOption
      ( long "text"
          <> metavar "description"
          <> help "Textual description of the item to add"
      )
    <*> optional
      ( option
          dayReader
          ( long "date"
              <> metavar "YYYY-MM-DD"
              <> help "Date of the item to add (default: today)"
          )
      )
    <*> option
      auto
      ( long "quantity"
          <> metavar "quantity"
          <> value 1
          <> help "Number of items of this kind"
      )
    <*> optional
      ( option
          auto
          ( long "value"
              <> metavar "value"
              <> help "Value of the item to add"
          )
      )
    <*> optional
      ( option
          auto
          ( long "price"
              <> metavar "price"
              <> help "Optional price of the item"
          )
      )
    <*> optional
      ( strOption
          ( long "category"
              <> metavar "category"
              <> help "Optional category of the item"
          )
      )
    <*> optional
      ( strOption
          ( long "container"
              <> metavar "container"
              <> help "Optional container in which this item is located"
          )
      )
    <*> optional
      ( strOption
          ( long "location"
              <> metavar "location"
              <> help "Optional location where this item is located"
          )
      )
    <*> optional
      ( option
          dayReader
          ( long "expiry"
              <> metavar "YYYY-MM-DD"
              <> help "Expiration Date of the item"
          )
      )
    <*> optional
      ( strOption
          ( long "photo"
              <> metavar "photo"
              <> help "Photo of the item (copied into the inventory)"
          )
      )

dayReader :: ReadM Day
dayReader = eitherReader $ \input ->
  maybe (Left $ "Invalid date '" ++ input ++ "', expected YYYY-MM-DD") Right (parseDay input)

removeParser :: Parser Command
removeParser = Remove <$> argument auto (metavar "Item ID")

consumeParser :: Parser Command
consumeParser = Consume <$> argument auto (metavar "Item ID")

showParser :: Parser Command
showParser = Show <$> argument auto (metavar "Item ID")

findParser :: Parser Command
findParser =
  Find
    <$> strOption
      ( long "regex"
          <> metavar "search regex"
          <> help "Regular expression for searching in description and category"
      )

serveParser :: Parser Command
serveParser =
  Serve
    <$> strOption
      ( long "host"
          <> metavar "HOST"
          <> value "127.0.0.1"
          <> showDefault
          <> help "Address to listen on; use 0.0.0.0 to allow access from other devices"
      )
    <*> option
      auto
      ( long "port"
          <> metavar "PORT"
          <> value 4200
          <> showDefault
          <> help "Port to listen on"
      )
    <*> switch
      ( long "dev"
          <> help "For working on inven: read styles and scripts from the current directory on every request and tell browsers not to cache anything"
      )

mainParser :: Parser Command
mainParser =
  subparser $
    cmd "add" addParser "Add item"
      <> cmd "find" findParser "Find item by reg. exp."
      <> cmd "remove" removeParser "Remove item"
      <> cmd "value" (pure Value) "Sum of all values"
      <> cmd "count" (pure Count) "Number of items"
      <> cmd "edit" (pure Edit) "Edit items in editor manually"
      <> cmd "consume" consumeParser "Consume item (i.e., decrement quantity)"
      <> cmd "prune" (pure Prune) "Clear items where quantity is zero"
      <> cmd "show" showParser "Show item"
      <> cmd "expired" (pure Expired) "List expired items"
      <> cmd "list" (pure List) "List all items"
      <> cmd "export" (pure Export) "Print all items as YAML (e.g. for backups)"
      <> cmd "serve" serveParser "Start web server for browsing inventory"
 where
  -- Each command with its own --help.
  cmd name parser desc = command name (info (parser <**> helper) (progDesc desc))

getParsedArgs :: IO Command
getParsedArgs = execParser $ info (mainParser <**> helper) fullDesc
