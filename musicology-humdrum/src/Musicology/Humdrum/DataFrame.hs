{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Musicology.Humdrum.DataFrame where

import Musicology.Humdrum

import Data.Foldable (Foldable (toList))
import Data.Functor ((<&>))
import Data.Kind (Type)
import Data.Maybe (listToMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Txt
import Data.Text.IO qualified as Txt
import Data.Typeable (Proxy (..), Typeable)
import DataFrame qualified as D
import DataFrame.Functions qualified as DF
import DataFrame.Internal.Column (Columnable)
import DataFrame.Internal.DataFrame (columns)
import DataFrame.Typed (TypedDataFrame)
import DataFrame.Typed qualified as DT
import DataFrame.Typed.Types (TypedDataFrame (..))
import GHC.Generics (Generic)
import GHC.TypeLits (ErrorMessage (..), KnownSymbol, Symbol, TypeError, symbolVal)
import Text.Megaparsec (errorBundlePretty)
import Text.Read.Lex (Lexeme (String))

data HDTokenContent a
  = HTCComment Text
  | HTCPathIndicator PathIndicator
  | HTCExclusive Text
  | HTCTandem Text
  | HTCNullInterpretation
  | HTCBarLine Text
  | HTCNullData
  | HTCData a
  deriving (Generic, Eq)

instance (Show a) => Show (HDTokenContent a) where
  show (HTCComment c) = "!" <> Txt.unpack c
  show (HTCPathIndicator pi) = show pi
  show (HTCExclusive ex) = "**" <> Txt.unpack ex
  show (HTCTandem td) = "*" <> Txt.unpack td
  show HTCNullInterpretation = "*"
  show (HTCBarLine bar) = "=" <> Txt.unpack bar
  show HTCNullData = "."
  show (HTCData d) = show d

getData :: HDTokenContent a -> Maybe a
getData (HTCData a) = Just a
getData _ = Nothing

newtype HDTokenWrapper a = HDTWrapper {unwrapHDT :: a}
  deriving (Generic, Eq, Functor)
  deriving newtype (Show)

data HDToken a = HDToken
  { token :: HDTokenContent a
  , global :: Bool
  , spine :: Maybe Int
  , path :: Maybe [PathDirection]
  , record :: Int
  , dataRecord :: Maybe Int
  , stop :: Maybe Int
  , exclusive :: Maybe Text
  , interpretations :: Maybe [Interpretation]
  , bar :: Maybe Int
  , doubleBar :: Maybe Int
  }
  deriving (Generic, Show)

type HDSchema a =
  '[ DT.Column "token" a
   , DT.Column "global" Bool
   , DT.Column "spine" (Maybe Int)
   , DT.Column "path" (Maybe [PathDirection])
   , DT.Column "record" Int
   , DT.Column "dataRecord" (Maybe Int)
   , DT.Column "stop" (Maybe Int)
   , DT.Column "exclusive" (Maybe Text)
   , DT.Column "interpretations" (Maybe [Interpretation])
   , DT.Column "bar" (Maybe Int)
   , DT.Column "doubleBar" (Maybe Int)
   ]

type HDDataFrame a = DT.TypedDataFrame (HDSchema a)

instance (Typeable a, Show a, Eq a) => DT.HasSchema (HDToken a) where
  type Schema (HDToken a) = HDSchema (HDTokenContent a)
  toColumns = DT.genericToColumns
  fromColumns = DT.genericFromColumns

tokensToDf
  :: (Typeable a, Show a, Eq a)
  => Seq.Seq (Token a) -> HDDataFrame (HDTokenContent a)
tokensToDf tokens = DT.fromRecordsTyped $ toList $ toRecord <$> tokens
 where
  toRecord (Token r tk) = case tk of
    GlobalCommentToken txt ->
      HDToken (HTCComment txt) True Nothing Nothing r Nothing Nothing Nothing Nothing Nothing Nothing
    LocalToken c sp p ex ints bar dbar ->
      let c' = contentToContent c
          (dr, stp) = case c of
            TCNullData dr -> (Just dr, Nothing)
            TCData dr stp _ -> (Just dr, Just stp)
            _ -> (Nothing, Nothing)
       in HDToken c' False (Just sp) (Just p) r dr stp (Just ex) (Just ints) (Just bar) (Just dbar)
  contentToContent = \case
    TCComment c -> HTCComment c
    TCPathIndicator pi -> HTCPathIndicator pi
    TCExclusive ex -> HTCExclusive ex
    TCTandem td -> HTCTandem td
    TCNullInterpretation -> HTCNullInterpretation
    TCBarLine bar -> HTCBarLine bar
    TCNullData _ -> HTCNullData
    TCData _ _ d -> HTCData d

readHdDfTest :: FilePath -> IO ()
readHdDfTest fn = do
  parsed <- parseHumdrumFile fn
  case parsed >>= interpretHumdrum of
    Left err -> Txt.putStrLn err
    Right tokens -> print $ tokensToDf tokens

readHumdrumDf :: FilePath -> IO (Either Text (HDDataFrame (HDTokenContent Text)))
readHumdrumDf fn = do
  parsed <- parseHumdrumFile fn
  pure $ parsed >>= interpretHumdrum <&> tokensToDf

parseHumdrumDf :: String -> Text -> Either Text (HDDataFrame (HDTokenContent Text))
parseHumdrumDf fn str = do
  parsed <- parseHumdrum fn str
  tokensToDf <$> interpretHumdrum parsed

-- filtering for token types
-- -------------------------

filterDataTokens :: forall a. (Columnable a) => HDDataFrame (HDTokenContent a) -> HDDataFrame a
filterDataTokens df =
  df
    D.|> DT.applyColumn @"token" getData
    D.|> DT.filterJust @"token"
