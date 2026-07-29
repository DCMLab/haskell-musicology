{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Musicology.Humdrum
import Musicology.Humdrum.Kern

import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import DataFrame ((|>))
import DataFrame qualified as D
import DataFrame.Functions qualified as F
import DataFrame.Typed (SchemaOptions (nameTransform))
import DataFrame.Typed qualified as DT
import DataFrame.Typed.IO.CSV qualified as DT
import Options.Applicative
import Options.Applicative (ParserInfo)
import System.IO (hPrint, stderr)

data Options = Opts
  { input :: Maybe FilePath
  , output :: Maybe FilePath
  , sep :: Char
  }

readSep :: String -> Either String Char
readSep = \case
  "c" -> Right ','
  "s" -> Right ';'
  "t" -> Right '\t'
  other -> Left $ "unrecognized separator: " <> other

opts :: Parser Options
opts =
  Opts
    <$> optional (argument str (metavar "INFILE"))
    <*> optional (argument str (metavar "OUT"))
    <*> option
      (eitherReader readSep)
      ( long "sep"
          <> short 's'
          <> metavar "SEP"
          <> help "The separator symbol used for the output file. Use c for comma, s for semicolon or t for tabulator."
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

$(DT.deriveSchemaFromTypeWith DT.defaultSchemaOptions{DT.nameTransform = drop 2} ''KernNote)

main = do
  options <- execParser opts'
  let infile = input options
  source <- maybe T.getContents T.readFile infile
  let result = do
        records <- parseHumdrum (fromMaybe "stdin" infile) source
        tokens <- interpretHumdrum records
        spines <- getKernSpines tokens
        kernSpines <- traverse parseKernSpine spines
        (notes, warnings) <- unzip <$> traverse getKernNotes kernSpines
        let df = DT.fromRecordsTyped $ concat notes
            out =
              df
                |> DT.sortBy [DT.Asc $ DT.col @"Onset"]
                |> DT.applyColumn @"Onset" showRatio
                |> DT.applyColumn @"Duration" showRatio
                |> DT.thaw
                |> D.toSeparated (sep options)
        pure (out, concat $ toList <$> warnings)
  case result of
    Left err -> T.hPutStrLn stderr err
    Right (out, warnings) -> do
      mapM_ (hPrint stderr) warnings
      case output options of
        Nothing -> T.putStr out
        Just outfile -> T.writeFile outfile out
 where
  showRatio ratio = show (numerator ratio) <> "/" <> show (denominator ratio)
