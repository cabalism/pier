-- Lists the packages in a Stackage snapshot file.
module Main (main) where

import Control.Exception (throw)
import qualified Data.HashMap.Strict as HM
import Data.Yaml
import Distribution.Pretty (prettyShow)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Pier.Build.Stackage

main = do
    [path] <- getArgs
    decoded <- decodeFileEither path
    case decoded of
        Left e -> throw e
        Right plan ->
            putStrLn . unlines . map prettyShow . HM.keys $ planPackages plan
