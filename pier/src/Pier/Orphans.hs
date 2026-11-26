-- | All-purpose module for defining orphan instances.
{-# OPTIONS_GHC -Wno-orphans #-}
module Pier.Orphans () where

import Data.Aeson.Types
import Development.Shake.Classes
import Distribution.Package
import Distribution.PackageDescription
import Distribution.Utils.ShortText
import Distribution.Version

import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Distribution.Parsec as Cabal

instance (Hashable k, Binary k, Binary v) => Binary (HM.HashMap k v) where
    put = put . HM.toList
    get = HM.fromList <$> get

instance Hashable FlagName
instance Hashable PackageId
instance Hashable PackageName
instance Hashable ComponentId
instance Hashable UnitId
instance Hashable UnqualComponentName
instance Hashable LibraryName
instance Hashable ShortText
instance Hashable Version

instance FromJSON Version where
    parseJSON = withText "Version" simpleParser

instance FromJSONKey Version where
    fromJSONKey = cabalKeyTextParser

instance FromJSON PackageName where
    parseJSON = withText "PackageName" simpleParser

instance FromJSONKey PackageName where
    fromJSONKey = cabalKeyTextParser

instance FromJSON FlagName where
    parseJSON = fmap mkFlagName . parseJSON

instance FromJSONKey FlagName where
    fromJSONKey = FromJSONKeyText (mkFlagName . T.unpack)

instance FromJSON PackageIdentifier where
    parseJSON = withText "PackageIdentifier" simpleParser

simpleParser :: Cabal.Parsec a => T.Text -> Parser a
simpleParser t = case Cabal.simpleParsec (T.unpack t) of
                        Just v -> pure v
                        Nothing -> fail $ "Unable to parse: "
                                            ++ show t

cabalKeyTextParser :: Cabal.Parsec a => FromJSONKeyFunction a
cabalKeyTextParser = FromJSONKeyTextParser simpleParser
