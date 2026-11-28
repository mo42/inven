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
  | Serve String Int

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

mainParser :: Parser Command
mainParser =
  subparser $
    command "add" (info addParser (progDesc "Add item"))
      <> command "find" (info findParser (progDesc "Find item by reg. exp."))
      <> command "remove" (info removeParser (progDesc "Remove item"))
      <> command "value" (info (pure Value) (progDesc "Sum of all values"))
      <> command "count" (info (pure Count) (progDesc "Number of items"))
      <> command "edit" (info (pure Edit) (progDesc "Edit items in editor manually"))
      <> command "consume" (info consumeParser (progDesc "Consume item (i.e., decrement quantity)"))
      <> command "prune" (info (pure Prune) (progDesc "Clear items where quantity is zero"))
      <> command "show" (info showParser (progDesc "Show item"))
      <> command "expired" (info (pure Expired) (progDesc "List expired items"))
      <> command "list" (info (pure List) (progDesc "List all items"))
      <> command "export" (info (pure Export) (progDesc "Print all items as YAML (e.g. for backups)"))
      <> command "serve" (info serveParser (progDesc "Start web server for browsing inventory"))

getParsedArgs :: IO Command
getParsedArgs = execParser $ info (mainParser <**> helper) fullDesc
