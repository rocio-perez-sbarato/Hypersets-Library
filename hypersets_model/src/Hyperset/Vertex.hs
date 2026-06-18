{-|
Module      : Hyperset.Vertex
Description : Module responsible for auxiliary functions operating on the `Vertex` type synonym
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Vertex where 

import Hyperset.Types
    ( System,
    SetExpr(SetOf, Expr, Ref),
    Equation(Equation),
    Vertex,
    RefHFS(..) )
import qualified Data.Set as Set

-- | Removes duplicates while preserving order
uniq :: Eq a => [a] -> [a]
uniq [] = []
uniq (x:xs)
    | x `elem` xs = uniq xs
    | otherwise   = x : uniq xs

-- | Counts the number of distinct vertices appearing in a 'RefHFS'.
--
--   Traversal avoids counting the same vertex more than once, even in
--   the presence of cycles or cross-references.

--   Examples:
--
--   > countVertices (RefS 0 [RefU ("a",1), RefU ("b",2)])
--   > 3
--
--   > countVertices (RefS 0 [RefU ("a",1), RefU ("a",1)])
--   > 2
countVertices :: RefHFS t -> Int
countVertices refhfs = Set.size (collectVertices refhfs Set.empty)
    where
        collectVertices (RefU (_, v)) seen
            | v `Set.member` seen = seen
            | otherwise           = Set.insert v seen
        collectVertices (RefS v children) seen
            | v `Set.member` seen = seen
            | otherwise           = foldr collectVertices (Set.insert v seen) children

-- | Assigns a unique vertex identifier to every variable and atomic
--   expression appearing in a system.
--
--   Variables are numbered first, preserving their order in the system.
--   Then, identifiers are assigned to atomic expressions ('Expr') that
--   are not already variables.

--   Example:
--   > exampleSystem = [Equation "a*" (SetOf [Expr "a", Ref "a*"])]
--   > buildVertexMap exampleSystem
--   > [("a*",0), ("a",1)] 
buildVertexMap :: System String -> [(String, Vertex)]
buildVertexMap system =
    let 
        varNames = map (\(Equation v _) -> v) system
        varMap = zip varNames [0..]
        exprElements = getSetExprElements system
        -- To filter duplicates in this names
        elementNames = filter (`notElem` varNames) exprElements
        exprMap = zip elementNames [length varMap ..]
    in varMap ++ exprMap

-- | Extracts all atomic expressions ('Expr') appearing in a system.
--
--   These elements behave as urelements: they may appear inside set
--   expressions but are not variables defined by equations. Therefore,
--   every equation must be traversed recursively to collect them.
--
--   Duplicate occurrences are removed.

--   Example:
--
--   > exampleSystem = [Equation "a*" (SetOf [Expr "a", Ref "a*"])]
--   > getSetExprElements exampleSystem
--   > ["a"]
getSetExprElements :: System String -> [String]
getSetExprElements system = uniq . concatMap extractFromEquation $ system
    where
        extractFromEquation (Equation _ expr) = extractFromSetExpr expr
        extractFromSetExpr (Expr t)      = [t]
        extractFromSetExpr (Ref _)       = []
        extractFromSetExpr (SetOf exprs) = concatMap extractFromSetExpr exprs

-- | Looks up 'a' in a list of tuples. 
-- Its intended use involves receiving a variable and returning its associated number in the varMap.
lookupList :: (Eq a, Show a) => a -> [(a, b)] -> b
lookupList k [] = error $ "No se encontró la clave: " ++ show k
lookupList k ((k', v):xs)
    | k == k'   = v
    | otherwise = lookupList k xs