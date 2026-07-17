{-# LANGUAGE OverloadedStrings #-}

module Musicology.Humdrum where

import Control.Monad (foldM, forM, void, zipWithM)
import Control.Monad.Combinators.NonEmpty qualified as NE
import Control.Monad.Trans.Class (MonadTrans (lift))
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, withExceptT)
import Control.Monad.Trans.State as ST (StateT (StateT, runStateT), get, modify')
import Data.Bifunctor (Bifunctor (first))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Void (Void)
import Text.Megaparsec hiding (Token)
import Text.Megaparsec.Char

type Parser = Parsec Void Text

parseFile :: FilePath -> Parser a -> IO (Either (ParseErrorBundle Text Void) a)
parseFile fn parser = do
  str <- T.readFile fn
  pure $ parse parser fn str

parseFileTest :: (Show a) => FilePath -> Parser a -> IO ()
parseFileTest fn parser = do
  str <- T.readFile fn
  parseTest parser str

notEol :: Char -> Bool
notEol a = a /= '\n' && a /= '\r'

notTab :: Char -> Bool
notTab a = a /= '\t' && notEol a

notSpace :: Char -> Bool
notSpace a = a /= ' ' && notTab a

endOfLine :: Parser ()
endOfLine = eof <|> void eol

endOfToken :: Parser ()
endOfToken = void tab <|> endOfLine

endOfSubToken :: Parser ()
endOfSubToken = void (char ' ') <|> endOfToken

newtype GlobalComment = GlobalComment Text
  deriving (Show, Eq)

-- >>> parse parseGlobalComment "" "!!test\n!!test"
-- Right (GlobalComment "test")

parseGlobalComment :: Parser GlobalComment
parseGlobalComment = do
  string "!!"
  content <- takeWhile1P Nothing (notEol)
  pure $ GlobalComment content

newtype LocalComments = LocalComments (NonEmpty Text)
  deriving (Show, Eq)

-- >>> parse parseLocalComments "" "!comment1\t!comment2"
-- Right (LocalComments ("comment1" :| ["comment2"]))

parseLocalComments :: Parser LocalComments
parseLocalComments = LocalComments <$> NE.sepBy1 parseLocalComment tab
 where
  parseLocalComment = do
    char '!'
    content <- takeWhileP (Just "token character") notTab
    pure content

newtype RawToken = RawToken (NonEmpty Text)
  deriving (Show, Eq)

newtype DataRecord = DataRecord (NonEmpty RawToken)
  deriving (Show, Eq)

-- >>> parse parseDataRecord "" "test\tsub1 sub2"
-- Right (DataRecord (Token ("test" :| []) :| [Token ("sub1" :| ["sub2"])]))

parseDataRecord :: Parser DataRecord
parseDataRecord = DataRecord <$> NE.sepBy1 parseToken tab
 where
  parseToken = fmap RawToken $ NE.sepBy1 parseSubToken (char ' ')
  parseSubToken = do
    subtoken <- takeWhile1P (Just "subtoken character") notSpace
    pure subtoken

data Interpretation
  = Exclusive Text
  | Tandem Text
  deriving (Eq)

instance Show Interpretation where
  show (Exclusive ex) = "**" <> T.unpack ex
  show (Tandem td) = "**" <> T.unpack td

getExclusive :: Interpretation -> Maybe Text
getExclusive (Exclusive ex) = Just ex
getExclusive _ = Nothing

getTandem :: Interpretation -> Maybe Text
getTandem (Tandem td) = Just td
getTandem _ = Nothing

data PathIndicator
  = PIAdd
  | PITerminate
  | PISplit
  | PIJoin
  | PISwap
  deriving (Eq)

instance Show PathIndicator where
  show PIAdd = "*+"
  show PITerminate = "*-"
  show PISplit = "*^"
  show PIJoin = "*v"
  show PISwap = "*x"

data Interpretations
  = DataInterpretations (NonEmpty (Maybe Interpretation))
  | SpineInterpretations (NonEmpty (Maybe PathIndicator))
  deriving (Show, Eq)

{-
>>> parse parseInterpretationRecord "" "**kern\t*\t*G"
Right (DataInterpretations (Just (Exclusive "kern") :| [Nothing,Just (Tandem "G")]))

>>> parse parseInterpretationRecord "" "*+\t*-\t*^\t*v\t*x\t*"
Right (SpineInterpretations (Just PIAdd :| [Just PITerminate,Just PISplit,Just PIJoin,Just PISwap,Nothing]))
-}

parseInterpretationRecord :: Parser Interpretations
parseInterpretationRecord = do
  lookAhead $ char '*'
  try parsePathIndicators <|> parseInterpretations

-- >>> parse parsePathIndicators "" "*+\t*-\t*^\t*v\t*x\t*"
-- Right (SpineInterpretations (Just PIAdd :| [Just PITerminate,Just PISplit,Just PIJoin,Just PISwap,Nothing]))

parsePathIndicators :: Parser Interpretations
parsePathIndicators = SpineInterpretations <$> NE.sepBy1 parseIndicator tab
 where
  parseIndicator :: Parser (Maybe PathIndicator)
  parseIndicator = do
    char '*'
    pi <-
      optional $
        choice
          [ char '+' >> pure PIAdd
          , char '-' >> pure PITerminate
          , char '^' >> pure PISplit
          , char 'v' >> pure PIJoin
          , char 'x' >> pure PISwap
          ]
    lookAhead endOfToken
    pure pi

-- >>> parse parseInterpretations "" "**kern\t*\t*G"
-- Right (DataInterpretations (Just (Exclusive "kern") :| [Nothing,Just (Tandem "G")]))

parseInterpretations :: Parser Interpretations
parseInterpretations = DataInterpretations <$> NE.sepBy1 parseInterpretation tab
 where
  parseInterpretation = do
    char '*'
    optional $ parseExclusive <|> parseTandem
  parseExclusive = do
    char '*'
    Exclusive <$> takeWhile1P (Just "exclusive interpretation") notTab
  parseTandem = do
    Tandem <$> takeWhile1P (Just "tandem interpretation") notTab

data HumdrumRecord
  = HRGlobal GlobalComment
  | HRLocal LocalComments
  | HRInterpretations Interpretations
  | HRData DataRecord
  deriving (Show, Eq)

humdrumParser :: Parser [HumdrumRecord]
humdrumParser = do
  records <-
    flip sepEndBy eol $
      choice
        [ HRGlobal <$> parseGlobalComment
        , HRLocal <$> parseLocalComments
        , HRInterpretations <$> parseInterpretationRecord
        , HRData <$> parseDataRecord
        ]
  eof
  pure records

parseHumdrum :: String -> Text -> Either Text [HumdrumRecord]
parseHumdrum fn input = first (T.pack . errorBundlePretty) $ parse humdrumParser fn input

parseHumdrumFile :: FilePath -> IO (Either Text [HumdrumRecord])
parseHumdrumFile fn = do
  str <- T.readFile fn
  pure $ parseHumdrum fn str

parseHdFileTest :: FilePath -> IO ()
parseHdFileTest fn = do
  parsed <- parseHumdrumFile fn
  case parsed of
    Left err -> T.putStrLn err
    Right x -> mapM_ print x

-- interpreting humdrum structure
-- ==============================
--
-- modeled after HumdrumR:
-- https://computational-cognitive-musicology-lab.github.io/humdrumR/reference/humTable.html

data Token a = Token
  { tkRecord :: Int
  -- ^ the record (= line) number in the file, starting at 0
  , tkToken :: Token' a
  -- ^ the token (global or local)
  }
  deriving (Eq)

instance (Show a) => Show (Token a) where
  show (Token r t) = show r <> ": " <> show t

data Token' a
  = LocalToken
      { tkContent :: TokenContent a
      -- ^ the content of the token
      , tkSpine :: Int
      -- ^ the number of the top-level spine from left to right, starting at 0
      , tkPath :: [PathDirection]
      {- ^ the path from the root of the spine as a list of branching directions (last to first)
      , tkStop :: Int
      -- ^ the subtoken index, starting at 0
      -}
      , tkExclusive :: Text
      -- ^ the currently active exclusive interpretation of the token
      , tkInterpretations :: [Interpretation]
      -- ^ all previous exclusive and tandem interpretations in this spine in order of appearance
      , tkBar :: Int
      -- ^ the bar number (0 before the first bar line)
      , tkDoubleBar :: Int
      -- ^ the number of double bar lines that have been passed
      }
  | GlobalCommentToken Text
  deriving (Eq)

instance (Show a) => Show (Token' a) where
  show (GlobalCommentToken g) = "!! " <> show g
  show (LocalToken c s p ex int bar dbar) =
    show bar <> "|" <> show dbar <> "\t" <> show c <> "\t@" <> show s <> "**" <> T.unpack ex <> show p <> "\t" <> show int

data TokenContent a
  = -- | a comment
    TCComment Text
  | -- | a path indicator
    TCPathIndicator PathIndicator
  | -- | an exclusive interpretation
    TCExclusive Text
  | -- | a tandem interpretation
    TCTandem Text
  | -- | a null interpretation (*)
    TCNullInterpretation
  | -- | a bar line
    TCBarLine Text
  | -- | null data (.) with data record index (starting at 0, only counts data records)
    TCNullData Int
  | -- | data (sub)token
    TCData
      { tcDataRecord :: Int
      -- ^ data record index (starting at 0, only counts data records)
      , tcStop :: Int
      -- ^ local subtoken index (starting at 0)
      , tcData :: a
      -- ^ data content
      }
  deriving (Eq)

instance (Show a) => Show (TokenContent a) where
  show (TCComment c) = "!" <> T.unpack c
  show (TCPathIndicator pi) = show pi
  show (TCExclusive ex) = "**" <> T.unpack ex
  show (TCTandem td) = "*" <> T.unpack td
  show TCNullInterpretation = "*"
  show (TCBarLine bar) = "=" <> T.unpack bar
  show (TCNullData drec) = show drec <> ": ."
  show (TCData drec stop d) = "r" <> show drec <> "s" <> show stop <> ": " <> show d

data PathDirection = LeftPath | RightPath
  deriving (Show, Eq)

data SpineState = SpineState
  { ssSpine :: Int
  , ssPath :: [PathDirection]
  , ssExclusive :: Maybe Text
  , ssInterpretations :: [Interpretation]
  , ssBar :: Int
  , ssDoubleBar :: Int
  }
  deriving (Show, Eq)

data HState = HState
  { hsRecord :: Int
  , hsDataRecord :: Int
  , hsSpines :: [SpineState]
  , hsSpineIdx :: Int
  }
  deriving (Show, Eq)

initialHState = HState 0 0 [] 0

errorAt :: HState -> Text -> Either Text b
errorAt state err = Left $ "l. " <> T.show (hsRecord state) <> ": " <> err

errorSpineMismatch :: HState -> [a] -> [b] -> Either Text c
errorSpineMismatch state spines tokens =
  errorAt state $
    "Wrong number of spines. Expected "
      <> T.show (length spines)
      <> " but got "
      <> T.show (length tokens)

mkTokenAt :: HState -> Token' a -> Token a
mkTokenAt (HState record _ _ _) token' = Token record token'

mkTokenIn :: HState -> SpineState -> TokenContent a -> Either Text (Token a)
mkTokenIn state spineSt@(SpineState spine path exclusiveM tandem bar dbar) content =
  case exclusiveM of
    Nothing -> errorAt state $ "Missing exclusive interpretation in spine " <> T.show spine
    Just exclusive -> Right $ mkTokenAt state $ LocalToken content spine path exclusive tandem bar dbar

interpretRecord :: HState -> HumdrumRecord -> Either Text (HState, [Token Text])
interpretRecord state record = do
  (state', tokens) <- case record of
    HRGlobal (GlobalComment comment) ->
      let
        token = mkTokenAt state $ GlobalCommentToken comment
       in
        Right (state, [token])
    HRLocal cs -> interpretLocalComments state cs
    HRInterpretations is -> interpretInterpretations state is
    HRData ds -> interpretData state ds
  Right (state'{hsRecord = hsRecord state' + 1}, tokens)
 where
  interpretNothing = Right (state, [])

interpretLocalComments :: HState -> LocalComments -> Either Text (HState, [Token Text])
interpretLocalComments state (LocalComments neComments)
  | spines == [] = errorAt state "Cannot have comments in spines before exclusive interpretations."
  | length comments /= length spines = errorSpineMismatch state spines comments
  | otherwise = do
      tokens <- zipWithM mkCommentToken comments spines
      Right (state, tokens)
 where
  spines = hsSpines state
  comments = NE.toList neComments
  mkCommentToken comment spine = mkTokenIn state spine (TCComment comment)

interpretInterpretations :: HState -> Interpretations -> Either Text (HState, [Token Text])
interpretInterpretations state (DataInterpretations isNE)
  | spines == [] = case sequence (fmap (>>= getExclusive) inters) of
      Nothing -> errorAt state $ "All spines must be started with an exclusive interpretation."
      Just exs ->
        let (tokens, spines') = unzip $ zipWith mkNewSpine exs [0 ..]
            state' = state{hsSpines = spines', hsSpineIdx = hsSpineIdx state + length exs}
         in Right (state', tokens)
  | length inters /= length spines = errorSpineMismatch state spines inters
  | otherwise = do
      (tokens, spines') <- unzip <$> zipWithM mkInterToken inters spines
      Right (state{hsSpines = spines'}, tokens)
 where
  spines = hsSpines state
  inters = NE.toList isNE
  mkExclusiveToken (SpineState spine path _exOld td bar dbar) ex = mkTokenAt state $ LocalToken (TCExclusive ex) spine path ex td bar dbar
  mkNewSpine exclusive i = (token, spine')
   where
    spine = SpineState i [] (Just exclusive) [] 0 0
    token = mkExclusiveToken spine exclusive
    spine' = spine{ssInterpretations = [Exclusive exclusive]}
  mkInterToken inter spine = case inter of
    Nothing -> (,spine) <$> mkTokenIn state spine TCNullInterpretation
    Just (Exclusive ex) ->
      let token = mkExclusiveToken spine ex
          spine' = spine{ssExclusive = Just ex, ssInterpretations = ssInterpretations spine <> [Exclusive ex]}
       in Right (token, spine')
    Just (Tandem td) -> do
      token <- mkTokenIn state spine (TCTandem td)
      let spine' = spine{ssInterpretations = ssInterpretations spine <> [Tandem td]}
      Right (token, spine')
interpretInterpretations state (SpineInterpretations is)
  | spines == [] = errorAt state $ "All spines must be started with an exclusive interpretation."
  | length spines /= length inters = errorSpineMismatch state spines inters
  | otherwise = do
      ((tokens, spines'), spineIdx') <- flip runStateT (hsSpineIdx state) $ go $ zip inters spines
      Right (state{hsSpines = spines', hsSpineIdx = spineIdx'}, tokens)
 where
  spines = hsSpines state
  inters = NE.toList is
  -- consumes a path indicator and the corrensponding spine states one-by-one.
  -- emits a list of tokens and a list of new spine states.
  -- updates the running spine index if necessary.
  go :: [(Maybe PathIndicator, SpineState)] -> StateT Int (Either Text) ([Token Text], [SpineState])
  go [] = lift $ Right ([], [])
  go ((inter, spine) : rest) = case inter of
    -- null token: do nothing to spines
    Nothing -> do
      token <- lift $ mkTokenIn state spine TCNullInterpretation
      (tokens', spines') <- go rest
      lift $ Right (token : tokens', spine : spines')
    -- add: introduce a new spine to the right
    Just PIAdd -> do
      token <- lift $ mkTokenIn state spine (TCPathIndicator PIAdd)
      newIdx <- ST.get
      let newSpine = SpineState newIdx [] Nothing [] (ssBar spine) (ssDoubleBar spine)
      ST.modify' (+ 1)
      (tokens', spines') <- go rest
      lift $ Right (token : tokens', spine : newSpine : spines')
    -- terminate: remove spine from list
    Just PITerminate -> do
      token <- lift $ mkTokenIn state spine (TCPathIndicator PITerminate)
      (tokens', spines') <- go rest
      lift $ Right (token : tokens', spines')
    -- split the spine, cons a new element to the paths
    Just PISplit -> do
      token <- lift $ mkTokenIn state spine (TCPathIndicator PISplit)
      let spinel = spine{ssPath = LeftPath : ssPath spine}
          spiner = spine{ssPath = RightPath : ssPath spine}
      (tokens', spines') <- go rest
      lift $ Right (token : tokens', spinel : spiner : spines')
    -- collect following "join" spines, keep left
    Just PIJoin -> do
      -- collect other "join" spines
      let (other, rest') = span (\(i, s) -> i == Just PIJoin) rest
      case other of
        [] -> lift $ errorAt state "Join path indicator requires at least one more joining spine."
        _ -> do
          -- create join tokens for all spines
          tokens <- lift $ forM (spine : (snd <$> other)) $ \sp -> mkTokenIn state sp (TCPathIndicator PIJoin)
          (tokens', spines') <- go rest'
          -- drop other spines
          lift $ Right (tokens <> tokens', spine : spines')
    Just PISwap -> case rest of
      -- check if next interpretation is "swap"
      (Just PISwap, spine2) : rest' ->
        -- check that no other interpretation is "swap"
        if any (\(pi, _) -> pi == Just PISwap) rest'
          then lift $ errorAt state "More than two swap path indicators."
          else do
            token1 <- lift $ mkTokenIn state spine $ TCPathIndicator PISwap
            token2 <- lift $ mkTokenIn state spine2 $ TCPathIndicator PISwap
            (tokens', spines') <- go rest'
            -- swap spines
            lift $ Right (token1 : token2 : tokens', spine2 : spine : spines')
      _ -> lift $ errorAt state "Swap indicator must be next to another swap indicator."

interpretData :: HState -> DataRecord -> Either Text (HState, [Token Text])
interpretData state (DataRecord tokensNE)
  | spines == [] = errorAt state "Cannot have data in spines before exclusive interpretations."
  | length tokens /= length spines = errorSpineMismatch state spines tokens
  | otherwise = do
      (spines', tokens') <- unzip <$> zipWithM mkDataToken spines tokens
      let state' = state{hsSpines = spines', hsDataRecord = hsDataRecord state + 1}
      Right (state', concat tokens')
 where
  tokens = NE.toList tokensNE
  spines = hsSpines state
  mkDataToken spine (RawToken token) = case token of
    -- single null token
    "." NE.:| [] -> do
      token <- mkTokenIn state spine (TCNullData $ hsDataRecord state)
      Right (spine, [token])
    -- null token with other subtokens -> error
    "." NE.:| _other -> errorAt state "Cannot have several null subtokens."
    -- bar line
    ('=' T.:< bar) NE.:| [] -> do
      token <- mkTokenIn state spine (TCBarLine bar)
      let spine' = spine{ssBar = ssBar spine + 1}
          spine'' = case bar of
            '=' T.:< _ -> spine'{ssDoubleBar = ssDoubleBar spine' + 1}
            _ -> spine'
      Right (spine, [token])
    -- bar line with other subtokens -> error
    ('=' T.:< bar) NE.:| _other -> errorAt state "Cannot have several barline subtokens."
    -- other: data (sub)tokens
    subtokens -> do
      tokens' <- zipWithM (mkSubToken spine) (NE.toList subtokens) [0 ..]
      Right (spine, tokens')
  mkSubToken spine content stop = mkTokenIn state spine $ TCData (hsDataRecord state) stop content

interpretHumdrum :: [HumdrumRecord] -> Either Text (Seq.Seq (Token Text))
interpretHumdrum records = do
  (_, tokens) <- foldM readRecord initState records
  Right $ tokens
 where
  initState = (initialHState, Seq.Empty)
  readRecord (state, tokens) record = do
    (state', newTokens) <- interpretRecord state record
    pure (state', tokens <> Seq.fromList newTokens)

readHdFileTest :: FilePath -> IO ()
readHdFileTest fn = do
  parsed <- parseHumdrumFile fn
  case parsed >>= interpretHumdrum of
    Left err -> T.putStrLn err
    Right tokens -> mapM_ print tokens
