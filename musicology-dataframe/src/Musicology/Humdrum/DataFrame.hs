{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Musicology.Humdrum.DataFrame where

import Musicology.Core (Tied)
import Musicology.Humdrum
import Musicology.Humdrum.Kern

import Control.Arrow ((>>>))
import Data.Bifunctor (first)
import Data.Foldable (Foldable (toList))
import Data.Functor ((<&>))
import Data.Kind (Type)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe)
import Data.Ratio (Ratio)
import Data.Text (Text)
import Data.Text qualified as Txt
import Data.Text.IO qualified as Txt
import Data.Typeable (Proxy (..), Typeable)
import DataFrame.Typed.Base (Append, Columnable, TypedDataFrame, (|>))
import DataFrame.Typed.Base qualified as DT
import DataFrame.Typed.Functions qualified as TF
import DataFrame.Typed.TH.Records qualified as DT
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

$(DT.deriveSchemaFromTypeWith DT.defaultSchemaOptions{DT.nameTransform = id} ''HDToken)

type HDSchema a = DT.SetColumnType "token" a (HDTokenSchema ())

type HDDataFrame a = TypedDataFrame (HDSchema a)

tokensToDf
  :: forall a t
   . (Typeable a, Show a, Eq a, Foldable t)
  => t (Token a) -> HDDataFrame (HDTokenContent a)
tokensToDf = DT.fromRecords . concatMap toRecords . toList
 where
  toRecords :: Token a -> [HDToken a]
  toRecords (Token r (TokenGlobalComment txt)) =
    [ HDToken
        { token = HTCComment txt
        , global = True
        , spine = Nothing
        , path = Nothing
        , record = r
        , dataRecord = Nothing
        , stop = Nothing
        , exclusive = Nothing
        , interpretations = Nothing
        , bar = Nothing
        , doubleBar = Nothing
        }
    ]
  toRecords (Token r (TokenLocal (LocalToken c sp p ex ints bar dbar))) =
    [ HDToken
        { token = content
        , global = False
        , spine = Just sp
        , path = Just p
        , record = r
        , dataRecord = dr
        , stop = stp
        , exclusive = Just ex
        , interpretations = Just ints
        , bar = Just bar
        , doubleBar = Just dbar
        }
    | (content, dr, stp) <- expandContent c
    ]

  expandContent = \case
    TCComment c -> plain (HTCComment c)
    TCPathIndicator pi -> plain (HTCPathIndicator pi)
    TCExclusive ex -> plain (HTCExclusive ex)
    TCTandem td -> plain (HTCTandem td)
    TCNullInterpretation -> plain HTCNullInterpretation
    TCBarLine bar -> plain (HTCBarLine bar)
    TCNullData drec -> [(HTCNullData drec, Just drec, Nothing)]
    TCData drec ds ->
      [(HTCData drec d, Just drec, Just stp) | (stp, d) <- zip [0 ..] (NE.toList ds)]
   where
    plain x = [(x, Nothing, Nothing)]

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
    |> DT.apply @"token" getData
    |> DT.filterJust @"token"

-- Dataframe Utilities for **kern
-- ==============================

-- | Parses the tokens in a dataframe as kern and adds a "kern" column
parseKernTokensDf
  :: HDDataFrame (HDTokenContent Text)
  -> Either Text (TypedDataFrame ('("kern", KernToken) ': HDSchema Text))
parseKernTokensDf df =
  df
    |> filterDataTokens
    |> DT.filter (TF.col @"exclusive" TF..==. TF.lit (Just @Text "kern"))
    |> getKernTokens
    |> first (Txt.pack . MPsc.errorBundlePretty)
 where
  parseToken :: Text -> Either (MPsc.ParseErrorBundle Text Void) KernToken
  parseToken = MPsc.parse parseBasicNote ""
  getKernTokens df = do
    notes <- traverse parseToken $ DT.columnAsVector @"token" df
    pure $ DT.insertVector @"kern" notes df

type KernFeatureCols =
  '[ '("pitch", KernPitch)
   , '("duration", Maybe (Ratio Int))
   , '("tie", Tied)
   , '("grace", Maybe GraceMarker)
   , '("perc", Maybe PercMarker)
   ]

{- | Adds columns for individual kern note features.
Requires a "kern" column in the input.
-}
addKernColumns
  :: TypedDataFrame ('("kern", KernToken) ': HDSchema Text)
  -> TypedDataFrame (Append ('("kern", KernToken) ': HDSchema Text) KernFeatureCols)
addKernColumns =
  DT.deriveMany
    ( DT.as @"pitch" (TF.lift kernTokenPitch $ TF.col @"kern") >>>
      DT.as @"duration" (TF.lift kernTokenDuration $ TF.col @"kern") >>>
      DT.as @"tie" (TF.lift kernTokenTie $ TF.col @"kern") >>>
      DT.as @"grace" (TF.lift kernTokenGrace $ TF.col @"kern") >>>
      DT.as @"perc" (TF.lift kernTokenPerc $ TF.col @"kern")
    )

kernBySpine
  :: TypedDataFrame ('("kern", KernToken) ': HDSchema Text)
  -> TypedDataFrame '[ '("spine", Maybe Int), '("kern_notes", [KernToken])]
kernBySpine df = df |> DT.select @'["kern", "spine"]
                    |> DT.groupBy @'["spine"]
                    |> DT.aggregate (DT.as @"kern_notes" (TF.collect (TF.col @"kern")))
