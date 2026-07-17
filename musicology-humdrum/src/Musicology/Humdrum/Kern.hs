{-# LANGUAGE OverloadedStrings #-}

module Musicology.Humdrum.Kern where

import Musicology.Core (Tied (..))
import Musicology.Humdrum
import Musicology.Humdrum.DataFrame
import Musicology.Pitch qualified as P

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Char (isLower, isUpper, toLower)
import Data.Functor (($>), (<&>))
import Data.Maybe (catMaybes)
import Data.Ratio (Ratio, (%))
import Data.Text qualified as T
import Data.Void (Void)
import DataFrame ((|>))
import DataFrame qualified as D
import DataFrame.Functions qualified as DF
import DataFrame.Typed qualified as DT
import Lens.Micro (Lens', mapMOf, (&), _1, _2, _3, _4, _5)
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

-- core symbols
-- ============

-- Pitch
-- -----

parsePitch :: Parser P.SPitch
parsePitch = do
  stemtone <- parseStemtone
  acc <- parseAccidentals
  pure $ stemtone P.+^ (P.chromaticSemitone P.^* acc)

parseStemtone :: Parser P.SPitch
parseStemtone = do
  letters <- choice $ parseLetters <$> ['a' .. 'g'] ++ ['A' .. 'G']
  let letter = T.head letters -- must have at least 1 (takeWhile1P)
      octave = if isLower letter then 3 + T.length letters else 4 - T.length letters
  stemtone <-
    case toLower letter of
      'a' -> pure P.a
      'b' -> pure P.b
      'c' -> pure P.c
      'd' -> pure P.d
      'e' -> pure P.e
      'f' -> pure P.f
      'g' -> pure P.g
      other -> fail $ "unexpected note-name letter " <> [other] -- can't happen
  pure $ stemtone P.nat octave
 where
  parseLetters a = takeWhile1P (Just "note-name letter") (== a)

parseAccidentals :: Parser Int
parseAccidentals = sharps <|> flats <|> nat
 where
  nat = optional (char 'n') >> pure 0
  sharps = takeWhile1P (Just "#") (== '#') >>= pure . T.length
  flats = takeWhile1P (Just "-") (== '-') >>= pure . negate . T.length

-- -- Pitch or Rest
-- -- -------------

data KernPitch
  = -- | a note with a pitch
    KernPitch P.SPitch
  | -- | a rest ('False' = normal, 'True' == whole bar)
    KernRest Bool
  deriving (Show, Eq)

parsePitchOrRest :: Parser KernPitch
parsePitchOrRest =
  (string "rr" >> pure (KernRest True))
    <|> (char 'r' >> pure (KernRest False))
    <|> (parsePitch <&> KernPitch)

-- Recip
-- -----

parseRecip :: Parser (Ratio Int)
parseRecip = do
  recip <- L.decimal
  dots <- takeWhileP (Just ".") (== '.') >>= pure . T.length
  let baseDuration = if recip == 0 then 2 else 1 % recip
      dotFactor = 2 - (1 % (2 ^ dots))
  pure $ baseDuration * dotFactor

-- Ties
-- ----

data TieMarker = TieOpen | TieContinue | TieClose
  deriving (Eq)

instance Show TieMarker where
  show TieOpen = "["
  show TieContinue = "_"
  show TieClose = "]"

parseTie :: Parser TieMarker
parseTie = open <|> continue <|> close
 where
  open = char '[' >> pure TieOpen
  continue = char '_' >> pure TieContinue
  close = char ']' >> pure TieClose

-- Grace notes (app, acc, groupetto)
-- ---------------------------------

data GraceMarker = Appoggiatura | Appoggiated | Acciaccatura | Groupetto
  deriving (Show, Eq)

parseGrace :: Parser GraceMarker
parseGrace =
  (char 'q' $> Acciaccatura)
    <|> (char 'Q' $> Groupetto)
    <|> (char 'P' $> Appoggiatura)
    <|> (char 'p' $> Appoggiated)

-- Percussion marker
-- -----------------

{- | An indicator of a percussive note (unpitched or semipitched)
For these notes, the given pitch is just notational and doesn't reflect the actual pitch of the note.
-}
data PercMarker
  = KernUnpitched
  | KernSemiPitched
  deriving (Show, Eq)

parsePercMarker :: Parser PercMarker
parsePercMarker = (string "RR" $> KernSemiPitched) <|> (char 'R' $> KernUnpitched)

-- Basic Kern Note
-- ---------------

{- | The essential information nedded to correctly interpret a **kern note:
- pitch
- duration in whole notes (except of grace notes)
- tie status
- marker for percussive (unpitched) notes

Non-essential information (slurs, articulations, ornaments, or stems and beams)
is not encoded.
-}
data KernNote
  = KernNote KernPitch (Ratio Int) Tied (Maybe GraceMarker) (Maybe PercMarker)
  | KernGraceNote KernPitch Tied (Maybe PercMarker)
  deriving (Show, Eq)

kernNotePitch :: KernNote -> KernPitch
kernNotePitch (KernNote p _ _ _ _) = p
kernNotePitch (KernGraceNote p _ _) = p

kernNoteDuration :: KernNote -> Maybe (Ratio Int)
kernNoteDuration (KernNote _ d _ _ _) = Just d
kernNoteDuration _ = Nothing

kernNoteTie :: KernNote -> Tied
kernNoteTie (KernNote _ _ t _ _) = t
kernNoteTie (KernGraceNote _ t _) = t

kernNoteGrace :: KernNote -> Maybe GraceMarker
kernNoteGrace (KernNote _ _ _ g _) = g
kernNoteGrace _ = Just Acciaccatura

kernNotePerc :: KernNote -> Maybe PercMarker
kernNotePerc (KernNote _ _ _ _ p) = p
kernNotePerc (KernGraceNote _ _ p) = p

type NoteInfos = (Maybe KernPitch, Maybe (Ratio Int), Maybe TieMarker, Maybe GraceMarker, Maybe PercMarker)

parseBasicNote :: Parser KernNote
parseBasicNote = do
  (pitch, dur, tie, grace, perc) <- parseNote initInfos
  pitch' <- case pitch of
    Nothing -> fail "Missing pitch or rest signifier in note."
    Just p -> pure p
  let tie' = case tie of
        Nothing -> Single
        Just TieOpen -> Starts
        Just TieContinue -> Continues
        Just TieClose -> Stops
  case grace of
    Just Acciaccatura -> pure $ KernGraceNote pitch' tie' perc
    _ -> case dur of
      Nothing -> fail "Missing duration value in note."
      Just dur' -> pure $ KernNote pitch' dur' tie' grace perc
 where
  initInfos :: NoteInfos
  initInfos = (Nothing, Nothing, Nothing, Nothing, Nothing)
  -- parses a note token bit by bit until fully consumed
  parseNote infos = do
    infos'M <- optional $ parseNotePart infos
    case infos'M of
      Nothing -> eof >> pure infos
      Just infos' -> parseNote infos'

  -- parses and interprets a single part of a note token
  parseNotePart :: NoteInfos -> Parser NoteInfos
  parseNotePart infos =
    (parsePitchOrRest >>= at _1 interpretPitch infos)
      <|> (parseRecip >>= at _2 (accept1 "duration") infos)
      <|> (parseTie >>= at _3 (accept1 "tie marker") infos)
      <|> (parseGrace >>= at _4 (accept1 "grace marker") infos)
      <|> (parsePercMarker >>= at _5 (accept1 "percussion marker") infos)
      <|> (ornaments >> pure infos)
      <|> (oneOf ("hijklouvxyzHIJKLNRUVWXYZ(){};'\"`~^:,/\\&?@%|<>" :: [Char]) >> pure infos)

  -- ornaments can be followed by R and need to be treated separately
  ornaments = choice $ parseOrnament <$> ("tTmMwWS$O" :: [Char])
  parseOrnament :: Char -> Parser ()
  parseOrnament o = (string (T.pack [o, 'R']) $> ()) <|> (char o $> ())

  -- Applies a parsing action to one element of the parsing tuple.
  at :: Lens' infos a -> (input -> a -> Parser a) -> infos -> input -> Parser infos
  at lens f infos input = mapMOf lens (f input) infos

  interpretPitch :: KernPitch -> (Maybe KernPitch) -> Parser (Maybe KernPitch)
  interpretPitch new given =
    case (given, new) of
      (Nothing, _) -> pure (Just new)
      (Just (KernRest w), KernPitch _p) -> pure (Just $ KernRest w)
      (Just (KernPitch _p), KernRest w) -> pure (Just $ KernRest w)
      (Just (KernRest _w), KernRest _w2) -> fail "Duplicate rest marker in note."
      (Just (KernPitch _p), KernPitch _p2) -> fail "Duplicate pitch in note."

  accept1 thing new given = case given of
    Nothing -> pure (Just new)
    Just _ -> fail $ "Duplicate " <> thing <> " in note."

-- Dataframe Utilities for **kern
-- ==============================

-- | Parses the tokens in a dataframe as kern and adds a "kern" column
parseKernTokens df =
  df
    |> filterDataTokens
    |> DT.filterWhere (DT.col @"exclusive" DT..==. DT.lit (Just @T.Text "kern"))
    |> getKernNotes
    |> first (T.pack . errorBundlePretty)
 where
  parseToken :: T.Text -> Either (ParseErrorBundle T.Text Void) KernNote
  parseToken = parse parseBasicNote ""
  getKernNotes df = do
    notes <- traverse parseToken $ DT.columnAsList @"token" df
    pure $ DT.insert @"kern" notes df

{- | Adds columns for individual kern note features.
Requires a "kern" column in the input.
-}
addKernColumns df =
  df
    |> DT.derive @"pitch" (DT.lift kernNotePitch $ DT.col @"kern")
    |> DT.derive @"duration" (DT.lift kernNoteDuration $ DT.col @"kern")
    |> DT.derive @"tie" (DT.lift kernNoteTie $ DT.col @"kern")
    |> DT.derive @"grace" (DT.lift kernNoteGrace $ DT.col @"kern")
    |> DT.derive @"perc" (DT.lift kernNotePerc $ DT.col @"kern")

kernBySpine df = df |> DT.select @["kern", "spine"] |> DT.groupBy @'["spine"] |> DT.aggregate (DT.as @"kern_notes" (DT.collect (DT.col @"kern")))
