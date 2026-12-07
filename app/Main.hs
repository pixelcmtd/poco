{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Cocoa as C
import Data.Char (isAlphaNum, isAscii)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Yaml as Y
import Options.Applicative
import System.Exit (die)
import Types
import qualified XComp as X

data Target = Cocoa | XComp deriving (Show, Read)

toOutput :: Target -> Maybe T.Text -> CompMap -> T.Text
toOutput Cocoa key = C.toPlist (fromMaybe "§" key) . C.toTrie
toOutput XComp key = maybe X.toXCompose X.toXComposeWithKey key

data CliArgs = CliArgs {target :: Target, composeKey :: Maybe T.Text, infile :: FilePath}

cliArgs :: Parser CliArgs
cliArgs =
  CliArgs
    <$> option auto (long "target" <> short 't' <> metavar "TARGET" <> help "the output format: Cocoa or XComp" <> showDefault <> value Cocoa)
    <*> optional (strOption (long "compose-key" <> short 'c' <> metavar "KEY" <> help "Cocoa key binding (default: §) or XComp keysym name (default: Multi_key)"))
    <*> strArgument (metavar "<input.yaml>")

main :: IO ()
main = execParser opts >>= go
  where
    opts =
      info
        (cliArgs <**> helper)
        ( fullDesc
            <> progDesc "Generates Cocoa/XCompose files from the input YAML file."
            <> header "poco - Generate compose files from portable mappings"
        )
    go (CliArgs {composeKey = Just key}) | T.null key =
      die "--compose-key cannot be empty"
    go (CliArgs {target = XComp, composeKey = Just key}) | not (T.all keysymChar key) =
      die "--compose-key for XComp must be a keysym name without angle brackets, such as section"
    go (CliArgs {target, composeKey, infile}) = do
      i <- Y.decodeFileThrow infile :: IO CompMap
      -- print i
      putStr . T.unpack $ toOutput target composeKey i
    keysymChar c = c == '_' || (isAscii c && isAlphaNum c)
