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

-- | Pretty-prints an 'HFS' value using standard set notation.
--
--   Urelements of type 'String' are displayed without quotation marks,
--   while all other values are rendered using 'show'.

--   Examples:
--
--   > prettyHFS (U "a")
--   > "a"
--
--   > prettyHFS (U 3)
--   > "3"
--
--   > prettyHFS (S [U "a", U "b"])
--   > "{a, b}"
--
--   > prettyHFS (S [U "a", S [U "b", U "c"]])
--   > "{a, {b, c}}"
--
--   > prettyHFS (S [])
--   > "{}"
prettyHFS :: (Show t, Typeable t) => HFS t -> String
prettyHFS (U x) = case cast x of
    Just s  -> s -- No " "
    Nothing -> show x  
prettyHFS (S []) = "{}"
prettyHFS (S xs) = "{" ++ intercalate ", " (map prettyHFS xs) ++ "}"