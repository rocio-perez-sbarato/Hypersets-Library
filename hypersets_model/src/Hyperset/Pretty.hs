{-|
Module      : Hyperset.Pretty
Description : Module responsible for rendering the `HFS` data type. It handles the visualization of this type as sets in ZFA.
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Pretty where
import Data.Typeable (cast, Typeable)
import Data.List (intercalate)
import Hyperset.Types ( HFS(..) )

-- | 'HFS' pretty print
prettyHFS :: (Show t, Typeable t) => HFS t -> String
prettyHFS (U x) = case cast x of
    Just s  -> s -- No " "
    Nothing -> show x  
prettyHFS (S []) = "{}"
prettyHFS (S xs) = "{" ++ intercalate ", " (map prettyHFS xs) ++ "}"