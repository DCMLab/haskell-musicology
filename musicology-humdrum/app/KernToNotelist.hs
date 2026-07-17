{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Musicology.Humdrum.DataFrame

import Data.Maybe (fromMaybe)
import Data.Text.IO qualified as T
import DataFrame ((|>))
import DataFrame qualified as D
import DataFrame.Functions qualified as F
import DataFrame.Internal.DataFrame (DataFrame (dataframeDimensions), getRowAsText)
import DataFrame.Typed qualified as DT
import DataFrame.Typed.IO.CSV qualified as DT
import Musicology.Humdrum.Kern (parseKernTokens)
import Options.Applicative
import Options.Applicative (ParserInfo)

data Options = Opts
  { input :: Maybe FilePath
  , output :: Maybe FilePath
  , sep :: Char
  }

opts :: Parser Options
opts =
  Opts
    <$> optional (argument str (metavar "INFILE"))
    <*> optional (argument str (metavar "OUT"))
    <*> option
      auto
      ( long "sep"
          <> short 's'
          <> metavar "SEP"
          <> help "The separator symbol used for the output file."
          <> value ','
      )

opts' :: ParserInfo Options
opts' =
  info
    (opts <**> helper)
    ( fullDesc
        <> progDesc "Convert a .krn file into a CSV/TSV file containing a list of all **kern notes."
        <> header "kern2notes -- convert **kern to CSV."
    )

main = do
  options <- execParser opts'
  let infile = input options
  source <- maybe T.getContents T.readFile infile
  case parseHumdrumDf (fromMaybe "stdin" infile) source of
    Left err -> T.putStrLn err
    Right df -> do
      case parseKernTokens df of
        Left err -> T.putStrLn err
        Right df -> do
          print df
          print $ dataframeDimensions (DT.thaw df)
          let out = D.toSeparated (sep options) $ DT.thaw df
          case output options of
            Nothing -> T.putStrLn out
            Just outfile -> T.writeFile outfile out

dfUnboxed = D.fromNamedColumns [("a", D.fromList [Nothing, Just 1 :: Maybe Int])]

dfBoxed = D.fromNamedColumns [("a", D.fromList [Nothing, Just [] :: Maybe [Int]])]
