{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module Musicology.Humdrum.Kern where

import Musicology.Core (AsWritten (..), HasPitch (..), HasTime (..), Pitched (..), Tied (..), Timed (..), asWrittenL)
import Musicology.Humdrum
import Musicology.Pitch qualified as P

import Control.Monad (foldM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.CPS (WriterT, runWriterT, tell)
import Data.Bifunctor (Bifunctor (second), first)
import Data.Char (isLower, isUpper, toLower)
import Data.Foldable (Foldable (toList))
import Data.Functor (($>), (<&>))
import Data.IntMap qualified as IntMap
import Data.List qualified as L
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes, mapMaybe)
import Data.Ratio (Ratio, (%))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Void (Void)
import Debug.Trace qualified as Debug
import Lens.Micro (Lens', mapMOf, (&), _1, _2, _3, _4, _5)
import Musicology.Time (TimeSignature (..))
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as Lex

-- core symbols
-- ============

-- Pitch
-- -----

parsePitch :: HDParser P.SPitch
parsePitch = do
  stemtone <- parseStemtone
  acc <- parseAccidentals
  pure $ stemtone P.+^ (P.chromaticSemitone P.^* acc)

parseStemtone :: HDParser P.SPitch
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

parseAccidentals :: HDParser Int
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

parsePitchOrRest :: HDParser KernPitch
parsePitchOrRest =
  (string "rr" >> pure (KernRest True))
    <|> (char 'r' >> pure (KernRest False))
    <|> (parsePitch <&> KernPitch)

-- Recip
-- -----

parseRecip :: HDParser (Ratio Int)
parseRecip = do
  recip <- Lex.decimal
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

parseTie :: HDParser TieMarker
parseTie = open <|> continue <|> close
 where
  open = char '[' >> pure TieOpen
  continue = char '_' >> pure TieContinue
  close = char ']' >> pure TieClose

-- Grace notes (app, acc, groupetto)
-- ---------------------------------

data GraceMarker = Appoggiatura | Appoggiated | Acciaccatura | Groupetto
  deriving (Show, Eq)

parseGrace :: HDParser GraceMarker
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

parsePercMarker :: HDParser PercMarker
parsePercMarker = (string "RR" $> KernSemiPitched) <|> (char 'R' $> KernUnpitched)

-- Basic Kern Note Token
-- ---------------------

{- | The essential information nedded to correctly interpret a **kern note token:
- pitch
- duration in whole notes (except of grace notes)
- tie status
- marker for percussive (unpitched) notes

Non-essential information (slurs, articulations, ornaments, or stems and beams)
is not encoded.
-}
data KernToken
  = KernToken KernPitch (Ratio Int) Tied (Maybe GraceMarker) (Maybe PercMarker)
  | KernGraceToken KernPitch Tied (Maybe PercMarker)
  deriving (Show, Eq)

kernTokenPitch :: KernToken -> KernPitch
kernTokenPitch (KernToken p _ _ _ _) = p
kernTokenPitch (KernGraceToken p _ _) = p

kernTokenDuration :: KernToken -> Maybe (Ratio Int)
kernTokenDuration (KernToken _ d _ _ _) = Just d
kernTokenDuration _ = Nothing

kernTokenTie :: KernToken -> Tied
kernTokenTie (KernToken _ _ t _ _) = t
kernTokenTie (KernGraceToken _ t _) = t

kernTokenGrace :: KernToken -> Maybe GraceMarker
kernTokenGrace (KernToken _ _ _ g _) = g
kernTokenGrace _ = Just Acciaccatura

kernTokenPerc :: KernToken -> Maybe PercMarker
kernTokenPerc (KernToken _ _ _ _ p) = p
kernTokenPerc (KernGraceToken _ _ p) = p

type NoteInfos = (Maybe KernPitch, Maybe (Ratio Int), Maybe TieMarker, Maybe GraceMarker, Maybe PercMarker)

parseBasicNote :: HDParser KernToken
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
    Just Acciaccatura -> pure $ KernGraceToken pitch' tie' perc
    _ -> case dur of
      Nothing -> fail "Missing duration value in note."
      Just dur' -> pure $ KernToken pitch' dur' tie' grace perc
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
  parseNotePart :: NoteInfos -> HDParser NoteInfos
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
  parseOrnament :: Char -> HDParser ()
  parseOrnament o = (string (T.pack [o, 'R']) $> ()) <|> (char o $> ())

  -- Applies a parsing action to one element of the parsing tuple.
  at :: Lens' infos a -> (input -> a -> HDParser a) -> infos -> input -> HDParser infos
  at lens f infos input = mapMOf lens (f input) infos

  interpretPitch :: KernPitch -> (Maybe KernPitch) -> HDParser (Maybe KernPitch)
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

-- Basic Kern Note
-- ---------------

{- | The essential information representing a **kern note event.
Rests are excluded and ties are merged.
- pitch
- onset and duration in whole notes (except of grace notes)
- marker for percussive (unpitched) notes

Non-essential information (slurs, articulations, ornaments, or stems and beams)
is not encoded.
-}
data KernNote
  = KernNote
  { knPitch :: P.SPitch
  , knOnset :: Ratio Int
  , knDuration :: Ratio Int
  , knGrace :: Maybe GraceMarker
  , knPerc :: Maybe PercMarker
  }
  deriving (Show, Eq)

instance Timed KernNote where
  type TimeOf KernNote = Ratio Int

instance HasTime KernNote where
  onsetL f note = fmap (\on' -> note{knOnset = on'}) (f $ knOnset note)
  offsetL f note = fmap (\off' -> note{knDuration = off' - knDuration note}) (f $ knOnset note + knDuration note)

instance Timed (AsWritten KernNote) where
  type TimeOf (AsWritten KernNote) = Ratio Int

instance HasTime (AsWritten KernNote) where
  onsetL = asWrittenL . onsetL
  offsetL = asWrittenL . offsetL

instance Pitched KernNote where
  type IntervalOf KernNote = P.SInterval
  type ReTypeInterval KernNote _ = KernNote

instance HasPitch KernNote where
  pitchL f note = fmap (\pitch' -> note{knPitch = pitch'}) (f $ knPitch note)

-- Processing **kern spines
-- ========================

{- | Takes a list of tokens and returns spine trees
for all spines containing kern representations.
-}
getKernSpines :: (Foldable t) => t (Token a) -> Either Text [SpineTree (LocalToken a)]
getKernSpines tokens = tokensToSpineTrees kernTokens
 where
  kernTokens = filter (\t -> tkExclusive t == "kern") localTokens
  localTokens = mapMaybe (tokenGetLocal . tkToken) $ toList tokens

-- | Takes a traversable of local tokens and tries to parse every data token as kern.
parseKernSpine :: (Traversable t) => t (LocalToken Text) -> Either Text (t (LocalToken KernToken))
parseKernSpine tokens = traverse parseToken tokens & first (T.pack . errorBundlePretty)
 where
  parseToken token = traverse (parse parseBasicNote "") token

-- | Internal: State used while exctracting notes from a kern spine
data GetKernNotesState = GKNS
  { gknsTime :: Ratio Int
  -- ^ current onset time
  , gknsOpenNotes :: [KernNote]
  -- ^ currently open ties
  }
  deriving (Show)

-- | Represents a warning about notes broken ties between notes.
data TieWarning
  = -- | notes with discontinued ties
    TieWarningDiscontinued [KernNote]
  | -- | a note that starts with a broken tie
    TieWarningStarted KernNote
  deriving (Eq)

instance Show TieWarning where
  show (TieWarningDiscontinued notes) =
    "Found notes with discontinued ties:\n" <> unlines (show <$> notes)
  show (TieWarningStarted note) =
    "Note continues a tie that doesn't exist: " <> show note

{- | Takes a spine tree of parsed kern tokens and tries to extract kern notes
with explicit onsets and know duration.
Returns the notes together with a list of warnings collected while trying to merge ties.
-}
getKernNotes :: SpineTree (LocalToken KernToken) -> Either Text ([KernNote], [(TieWarning, Ratio Int)])
getKernNotes tree = fmap (second toList) $ runWriterT $ do
  (notes, leftover) <- go initState tree
  pure $ leftover <> notes
 where
  initState = GKNS 0 []

  go state@(GKNS time open) tree = case tree of
    -- leaf: no new notes
    STEnd ->
      -- Debug.trace ("end state: " <> show state) $
      pure ([], open)
    -- branch: collect notes from both branches, reset open notes for new spine
    STBranch branchType left right -> do
      -- Debug.traceM $ "branch state: " <> show state
      -- handling of leftover notes:
      -- If branch is "new", handle branches independently, combine leftovers.
      -- If branch is "split", leftovers from left become open for right,
      -- and leftovers from right are total leftovers.
      (leftNotes, leftLeftover) <- go state left
      (rightNotes, rightLeftover) <-
        if branchType == New
          then go state{gknsOpenNotes = []} right
          else go state{gknsOpenNotes = leftLeftover} right
      let leftover =
            if branchType == New
              then leftLeftover <> rightLeftover
              else rightLeftover
      pure $ (leftNotes <> rightNotes, leftover)
    -- new token: take notes and update state
    STToken token rest ->
      -- Debug.trace ("token state: " <> show state) $
      case tkContent token of
        TCData _ subtokens@(tok0 NE.:| _) -> do
          let dur = case tok0 of
                KernToken _ dur _ _ _ -> dur
                KernGraceToken _ _ _ -> 0
          (stillOpen, notes', nowOpen) <- foldM (mkNote dur time) (open, [], []) subtokens
          -- warn if previously open notes have not been continued
          let state' = GKNS (gknsTime state + dur) (reverse nowOpen)
          (restNotes, restLeftover) <- go state' rest
          unless (null restLeftover) $ tell $ Seq.singleton (TieWarningDiscontinued stillOpen, time)
          pure $ (reverse notes' <> restLeftover <> restNotes, stillOpen)
        _ -> go state rest

  mkNote tokenDur time (open, acc, newOpen) token = do
    let (pitch, dur, tie, grace, perc) = case token of
          KernToken pitch dur tie grace perc -> (pitch, dur, tie, grace, perc)
          KernGraceToken pitch tie perc -> (pitch, 0, tie, Just Acciaccatura, perc)
    -- check that duration matches, otherwise throw error
    when (tokenDur /= dur) $ lift $ Left $ "Subtoken " <> T.show token <> " has wrong duration, expected " <> T.show tokenDur <> "."
    case pitch of
      KernRest _ -> pure (open, acc, newOpen)
      KernPitch pitch -> case tie of
        -- single: just add the new note
        Single -> pure (open, KernNote pitch time dur grace perc : acc, newOpen)
        -- tie starts: add new note to newOpen
        Starts ->
          let note = KernNote pitch time dur grace perc
           in pure (open, acc, note : newOpen)
        -- tie stops: combine with open note and remove that one
        Stops -> case L.find (\o -> knPitch o == pitch) open of
          Nothing -> do
            let note = KernNote pitch time dur grace perc
            tell $ Seq.singleton (TieWarningStarted note, time)
            pure (open, note : acc, newOpen)
          Just o@(KernNote _ oOnset oDur _ _) ->
            let note = KernNote pitch oOnset (oDur + dur) grace perc
             in pure (L.delete o open, note : acc, newOpen)
        -- tie continues: combine with open note and remove that one,
        --   add new note to newOpen
        Continues -> case L.find (\o -> knPitch o == pitch) open of
          Nothing -> do
            let note = KernNote pitch time dur grace perc
            tell $ Seq.singleton (TieWarningStarted note, time)
            pure (open, acc, note : newOpen)
          Just o@(KernNote _ oOnset oDur _ _) ->
            let note = KernNote pitch oOnset (oDur + dur) grace perc
             in pure (L.delete o open, acc, note : newOpen)

-- Time Signatures
-- ===============

parseTimeSig :: HDParser TimeSignature
parseTimeSig = do
  char 'M'
  num <- Lex.decimal
  char '/'
  denom <- Lex.decimal
  pure $ TS num denom

getKernTimeSigs :: SpineTree (LocalToken KernToken) -> [(Ratio Int, TimeSignature)]
getKernTimeSigs tree = go (0 % 1) tree
 where
  go time STEnd = []
  go time (STBranch _branchType left _right) = go time left
  go time (STToken token rest) =
    let
      (time', newsig) = case tkContent token of
        -- data token: just advance time
        TCData _ (tok0 NE.:| _) -> case tok0 of
          KernToken _ dur _ _ _ -> (dur, Nothing)
          KernGraceToken _ _ _ -> (0, Nothing)
        -- tandem token: try to parse timesig
        TCTandem str -> case parseMaybe parseTimeSig str of
          Nothing -> (0, Nothing)
          Just timesig -> (0, Just (time, timesig))
        -- other: do nothing
        _ -> (0, Nothing)
      otherSigs = go time' rest
     in
      case newsig of
        Just sig -> sig : otherSigs
        Nothing -> otherSigs

-- testing
-- -------

fileKernNotesTest fn = do
  records <- parseHumdrumFile fn
  let out = do
        tokens <- records >>= interpretHumdrum
        spines <- getKernSpines tokens
        -- pure spines
        kernSpines <- traverse parseKernSpine spines
        pure kernSpines
        traverse getKernNotes kernSpines
  case out of
    Left err -> T.putStrLn err
    Right res -> mapM_ printOut res
 where
  printOut (notes, warnings) = do
    putStrLn "notes:"
    mapM_ print notes
    putStrLn "warnings:"
    mapM_ print warnings

fileKernTimesigsTest fn = do
  records <- parseHumdrumFile fn
  let out = do
        tokens <- records >>= interpretHumdrum
        spines <- getKernSpines tokens
        -- pure spines
        kernSpine <- case spines of
          [] -> Left "no kern spines"
          spine : _ -> parseKernSpine spine
        pure $ getKernTimeSigs kernSpine
  case out of
    Left err -> T.putStrLn err
    Right res -> mapM_ print res
 where

-- printOut (notes, warnings) = do
--   putStrLn "notes:"
--   mapM_ print notes
--   putStrLn "warnings:"
--   mapM_ print warnings
