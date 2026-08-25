{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Musicology.Humdrum.DataFrame where

import Musicology.Humdrum
import Musicology.Humdrum.Kern

import Data.Bifunctor (first)
import Data.Foldable (Foldable (toList))
import Data.Functor ((<&>))
import Data.Kind (Type)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Txt
import Data.Text.IO qualified as Txt
import Data.Typeable (Proxy (..), Typeable)
import DataFrame ((|>))
import DataFrame qualified as D
import DataFrame.Functions qualified as DF
import DataFrame.Core (Columnable)
-- import DataFrame.Internal.DataFrame (columns)
import DataFrame.Typed (TypedDataFrame)
import DataFrame.Typed qualified as DT
import DataFrame.Typed.Types (TypedDataFrame (..))
import GHC.Generics (Generic)
import GHC.TypeLits (ErrorMessage (..), KnownSymbol, Symbol, TypeError, symbolVal)
import Text.Megaparsec qualified as MPsc
import Data.Void (Void)

data HDTokenContent a
  = HTCComment Text
  | HTCPathIndicator (PathIndicator Int)
  | HTCExclusive Text
  | HTCTandem Text
  | HTCNullInterpretation
  | HTCBarLine Text
  | HTCNullData Int
  | HTCData Int a
  deriving (Generic, Eq)

instance (Show a) => Show (HDTokenContent a) where
  show (HTCComment c) = "!" <> Txt.unpack c
  show (HTCPathIndicator pi) = show pi
  show (HTCExclusive ex) = "**" <> Txt.unpack ex
  show (HTCTandem td) = "*" <> Txt.unpack td
  show HTCNullInterpretation = "*"
  show (HTCBarLine bar) = "=" <> Txt.unpack bar
  show (HTCNullData _drec) = "."
  show (HTCData _drec d) = show d

getData :: HDTokenContent a -> Maybe a
getData (HTCData _ a) = Just a
getData _ = Nothing

newtype HDTokenWrapper a = HDTWrapper {unwrapHDT :: a}
  deriving (Generic, Eq, Functor)
  deriving newtype (Show)

data HDToken a = HDToken
  { token :: HDTokenContent a
  , global :: Bool
  , spine :: Maybe Int
  , path :: Maybe SpinePath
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
   , DT.Column "path" (Maybe SpinePath)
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
  :: forall a t
   . (Typeable a, Show a, Eq a, Foldable t)
  => t (Token a) -> HDDataFrame (HDTokenContent a)
tokensToDf tokens = DT.fromRecordsTyped $ concatMap toRecords $ toList tokens
 where
  toRecords :: Token a -> [HDToken a]
  toRecords (Token r tk) = case tk of
    TokenGlobalComment txt ->
      [HDToken (HTCComment txt) True Nothing Nothing r Nothing Nothing Nothing Nothing Nothing Nothing]
    TokenLocal (LocalToken c sp p ex ints bar dbar) ->
      let contents = contentToContents c
          mkRecord :: HDTokenContent a -> Int -> HDToken a
          mkRecord content stpi = HDToken content False (Just sp) (Just p) r dr stp (Just ex) (Just ints) (Just bar) (Just dbar)
           where
            (dr, stp) = case content of
              HTCNullData dr -> (Just dr, Nothing)
              HTCData dr _ -> (Just dr, Just stpi)
              _ -> (Nothing, Nothing)
       in zipWith mkRecord contents [0 ..]
  contentToContents = \case
    TCComment c -> [HTCComment c]
    TCPathIndicator pi -> [HTCPathIndicator pi]
    TCExclusive ex -> [HTCExclusive ex]
    TCTandem td -> [HTCTandem td]
    TCNullInterpretation -> [HTCNullInterpretation]
    TCBarLine bar -> [HTCBarLine bar]
    TCNullData drec -> [HTCNullData drec]
    TCData drec d -> HTCData drec <$> NE.toList d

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

-- Dataframe Utilities for **kern
-- ==============================

-- | Parses the tokens in a dataframe as kern and adds a "kern" column
parseKernTokensDf df =
  df
    |> filterDataTokens
    |> DT.filterWhere (DT.col @"exclusive" DT..==. DT.lit (Just @Text "kern"))
    |> getKernTokens
    |> first (Txt.pack . MPsc.errorBundlePretty)
 where
  parseToken :: Text -> Either (MPsc.ParseErrorBundle Text Void) KernToken
  parseToken = MPsc.parse parseBasicNote ""
  getKernTokens df = do
    notes <- traverse parseToken $ DT.columnAsList @"token" df
    pure $ DT.insert @"kern" notes df

{- | Adds columns for individual kern note features.
Requires a "kern" column in the input.
-}
addKernColumns df =
  df
    |> DT.derive @"pitch" (DT.lift kernTokenPitch $ DT.col @"kern")
    |> DT.derive @"duration" (DT.lift kernTokenDuration $ DT.col @"kern")
    |> DT.derive @"tie" (DT.lift kernTokenTie $ DT.col @"kern")
    |> DT.derive @"grace" (DT.lift kernTokenGrace $ DT.col @"kern")
    |> DT.derive @"perc" (DT.lift kernTokenPerc $ DT.col @"kern")

kernBySpine df = df |> DT.select @["kern", "spine"] |> DT.groupBy @'["spine"] |> DT.aggregate (DT.as @"kern_notes" (DT.collect (DT.col @"kern")))
