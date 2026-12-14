{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Musicology.MusicXML.DataFrame
  ( notesToFrame
  ) where

import Data.Ratio
import DataFrame.Typed.Base qualified as DT
import DataFrame.Typed.TH.Records qualified as DT
import Musicology.MusicXML
import Musicology.Pitch.Spelled

$(DT.deriveSchemaFromTypeWith DT.defaultSchemaOptions{DT.nameTransform = drop 1} ''XmlNote)

notesToFrame :: [XmlNote] -> DT.TypedDataFrame XmlNoteSchema
notesToFrame notes = DT.fromRecords notes
