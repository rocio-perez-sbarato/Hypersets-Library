{-|
Module      : Hyperset.SetToGraph
Description : Module responsible for converting the `HFS` data type into the `LabGraph` data type,
preserving the inheritance structure proposed by `HFS`.
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.SetToGraph where 
import Hyperset.Types
        ( LabGraph(..), Labeling, Graph, RefHFS(..), ID, Label ) 
import Hyperset.Vertex ( countVertices ) 
import Data.Array ( listArray )
import Data.List (nub)

-- | Constructs the 'LabGraph', taking a 'Labeling' as a parameter
setToLabGraph :: RefHFS t -> Labeling Label -> LabGraph Label
setToLabGraph refhfs labeling =
    let g = setToGraph refhfs
    in LabGraph g labeling

-- | Converts an 'HFS' set into its associated accessible pointed graph. 
-- This graph represents the membership structure of the set.
-- 
-- Vertices correspond to the elements of the transitive closure of the
-- input set (including atoms), and edges encode the inverse membership
-- relation. The root vertex represents the original set.
setToGraph :: RefHFS t -> Graph
setToGraph refhfs =
    let n = countVertices refhfs
    in listArray (0, n - 1) [getChildren refhfs v | v <- [0..n-1]]

-- | Given a 'RefHFS', it obtains the 'ID' of its children 
--
-- Retrieves the identifiers of the immediate children of a target vertex.
--
--      * If the current vertex is the target, return the identifiers of its
--      direct children.
--      * Otherwise, recursively search each child subtree for the target.
--      * Atomic vertices have no children.
--      * Duplicate identifiers are removed from the final result.

-- Example:
--
-- @
-- getChildren (RefS 1 [RefS 2 [], RefS 3 []]) 1
-- == [2,3]
-- @
getChildren :: RefHFS t -> ID -> [ID]
getChildren (RefU (_, v)) target = []
getChildren (RefS v children) target
    | v == target = nub $ map getVertex children
    | otherwise   = nub $ concatMap (\child -> getChildren child target) children
    where
        getVertex (RefU (_, v)) = v
        getVertex (RefS v _)     = v