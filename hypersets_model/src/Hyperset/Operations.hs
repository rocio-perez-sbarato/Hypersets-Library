{-|
Module      : Hyperset.Operations
Description : Module containing basic set operations
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Operations where
import Hyperset.Types ( HFS(..), RefHFS(..) ) 


-- | Recursively computes the union of two 'HFS' values.
--   Unlike the classical union operation on pure sets, 
--   this version operates on 'HFS' values, which may contain urelements.
--
--   Case 'U': collect the values of the form @U x@ into a list to build a set.
--   Case 'S': concatenate the lists corresponding to the component sets.

--   Examples:
--
--   > unionHFS (U "a") (U "b")
--   > S [U "a", U "b"]
--
--   > unionHFS (S [U "a"]) (U "b")
--   > S [U "a", U "b"]
--
--   > unionHFS (S [U "a"]) (S [U "b", U "c"])
--   > S [U "a", U "b", U "c"]
--
--   Duplicate elements are removed by 'unionList':
--
--   > unionHFS (S [U "a"]) (S [U "a", U "b"])
--   > S [U "a", U "b"]
unionHFS :: Eq t => HFS t -> HFS t -> HFS t
unionHFS (S xs) (S ys) = S (unionList xs ys)
unionHFS (S xs) y      = S (unionList xs [y]) 
unionHFS x      (S ys) = S (unionList [x] ys)
unionHFS x      y      = S (unionList [x] [y]) 

-- | Union of lists without duplicate elements
unionList :: Eq t => [HFS t] -> [HFS t] -> [HFS t]
unionList xs ys = xs ++ [ y | y <- ys, y `notElem` xs ]

-- | Definition of the empty set as 'S []'
isEmpty :: HFS t -> Bool
isEmpty (S []) = True
isEmpty _      = False

-- | Converts from 'RefHFS' to 'HFS' by excluding every 'ID'
justHereditary :: RefHFS a -> HFS a
justHereditary (RefU (x,z)) = U x
justHereditary (RefS x xs) = S newList 
    where 
        newList = map justHereditary xs 