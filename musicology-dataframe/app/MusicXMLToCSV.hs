{-# LANGUAGE OverloadedStrings #-}
module Main where

import Musicology.MusicXML
import Musicology.MusicXML.DataFrame
import Musicology.Pitch (SPitch, showNotationT)
-- import qualified Pipes as P
-- import Frames.CSV (produceCSV)
-- import Frames.ShowCSV
import Data.Ratio
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import DataFrame.Typed.Base ((|>))
import DataFrame.Typed.Base qualified as DT
import DataFrame.Typed.Functions qualified as TF
import qualified Data.Text.IO as T

main :: IO ()
main = do
  let input = getContents
      output = putStrLn
  txt <- input
  let xml = parseWithoutIds $ TL.pack txt
      df = notesToFrame (xmlNotes xml)
      out = df |> DT.sortBy [TF.asc $ TF.col @"onsetHeard"]
               |> DT.applyMany @'["onsetWritten", "offsetWritten", "onsetHeard", "offsetHeard"] showRatio
               |> DT.apply @"pitch" showNotationT
               |> DT.toSeparated ','
  T.putStrLn out
 where
  showRatio ratio = T.show (numerator ratio) <> "/" <> T.show (denominator ratio)
