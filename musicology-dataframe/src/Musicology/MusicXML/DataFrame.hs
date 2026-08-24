{-# LANGUAGE TypeFamilies #-}

module Musicology.MusicXML.DataFrame
  ( XmlRecord
  , xmlNoteToRecord
  , notesToFrame
  ) where

import Data.Ratio
import Data.Vector qualified as V
import Data.Vinyl.Core (Rec (..))
import Frames
import Frames.InCore (VectorFor)
import Musicology.MusicXML
import Musicology.Pitch.Spelled

type instance VectorFor (Ratio Int) = V.Vector
type instance VectorFor (Maybe String) = V.Vector
type instance VectorFor SPitch = V.Vector

type XmlRecord =
  Record
    '[ "onsetWritten" :-> Ratio Int
     , "offsetWritten" :-> Ratio Int
     , "onsetHeard" :-> Ratio Int
     , "offsetHeard" :-> Ratio Int
     , "pitch" :-> SPitch
     , "part" :-> Int
     , "id" :-> Maybe String
     ]

xmlNoteToRecord :: XmlNote -> XmlRecord
xmlNoteToRecord (XmlNote onW offW onH offH p part id) =
  onW &: offW &: onH &: offH &: p &: part &: id &: RNil

notesToFrame :: [XmlNote] -> Frame XmlRecord
notesToFrame notes = toFrame $ map xmlNoteToRecord notes
