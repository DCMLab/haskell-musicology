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
import DataFrame ((|>))
import DataFrame qualified as D
import DataFrame.Typed qualified as DT
import qualified Data.Text.IO as T

-- instance ShowCSV i => ShowCSV (Ratio i) where
--   showCSV r = showCSV (numerator r) <> "//" <> showCSV (denominator r)

-- instance ShowCSV String where
--   showCSV = showCSV . T.pack

-- instance ShowCSV a => ShowCSV (Maybe a) where
--   showCSV Nothing  = "NA"
--   showCSV (Just a) = showCSV a

-- instance ShowCSV SPitch where
--   showCSV a = showNotationT a

main :: IO ()
main = do
  let input = getContents
      output = putStrLn
  txt <- input
  let xml = parseWithoutIds $ TL.pack txt
      df = notesToFrame (xmlNotes xml)
      out = df |> DT.sortBy [DT.Asc $ DT.col @"onsetHeard"]
               |> DT.applyColumn @"onsetWritten" showRatio
               |> DT.applyColumn @"offsetWritten" showRatio
               |> DT.applyColumn @"onsetHeard" showRatio
               |> DT.applyColumn @"offsetHeard" showRatio
               |> DT.applyColumn @"pitch" showNotationT
               |> DT.thaw
               |> D.toSeparated ','
  T.putStrLn out
 where
  showRatio ratio = T.show (numerator ratio) <> "/" <> T.show (denominator ratio)

  -- P.runEffect $ P.for (produceCSV $ notesToFrame $ xmlNotes xml) (P.lift . output)
