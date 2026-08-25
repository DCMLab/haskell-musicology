{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Musicology.MusicXML.DataFrame
  ( notesToFrame
  ) where

import Data.Ratio
import DataFrame.Typed qualified as DT
import Musicology.MusicXML
import Musicology.Pitch.Spelled

$(DT.deriveSchemaFromTypeWith DT.defaultSchemaOptions{DT.nameTransform = drop 1} ''XmlNote)

notesToFrame :: [XmlNote] -> DT.TypedDataFrame XmlNoteSchema
notesToFrame notes = DT.fromRecordsTyped notes -- toFrame $ map xmlNoteToRecord notes

-- import Data.Vector qualified as V
-- import Data.Vinyl.Core (Rec (..))
-- import Frames
-- import Frames.InCore (VectorFor)

-- type XmlSchema =
--   '[ DT.Column "onsetWritten" (Ratio Int)
--    , DT.Column "offsetWritten" (Ratio Int)
--    , DT.Column "onsetHeard" (Ratio Int)
--    , DT.Column "offsetHeard" (Ratio Int)
--    , DT.Column "pitch" SPitch
--    , DT.Column "part" Int
--    , DT.Column "id" (Maybe String)
--    ]

-- xmlNoteToRecord :: XmlNote -> XmlRecord
-- xmlNoteToRecord (XmlNote onW offW onH offH p part id) =
--   onW &: offW &: onH &: offH &: p &: part &: id &: RNil
