{-|
Module      : Hyperset.Decorator
Description : Module responsible for the decoration of labeled graphs 
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Decorator where
import Data.Array ( Array, (!), bounds, indices, listArray )
import Hyperset.Types
        ( Labeling, Vertex, HFS(..), Graph, LabGraph(..) )
import Hyperset.Operations ( unionHFS )
import Hyperset.Pretty (prettyHFS)

-- | Creates an array where each vertex is paired with its decoration
computeDecorations :: LabGraph String -> Array Vertex (HFS String)
computeDecorations (LabGraph gr label) =
    listArray (bounds gr)
        [ decorate gr label [] v | v <- indices gr ]

-- | Decoration of node v with the following logic
--
--      * If v has children, then its decorations is its label plus the decoration of its children
--      * If v has no children, then its decorations is its label
--      * If v has already been visited in the decoration of itself, then we are in a loop and we cut it by stating d(v)
-- 
--  Note that nodes corresponding to atoms are labeled with an urlement

-- Example:
--
--   Consider the system:
--
--   > exampleSystem =
--   >   [ Equation "a*" (SetOf [Expr "a", Ref "a*"]) ]
--   >
--   > refHFS = denoteSystem exampleSystem "a*"
--   > -- RefS 0 [RefU ("a",1), RefU ("a*",0)]
--   >
--   > graph = setToGraph refHFS
--   > -- array (0,1) [(0,[1,0]), (1,[])]
--   >
--   > exampleSystemLabeling :: Labeling String
--   > exampleSystemLabeling 0 = S [U "a", U "a*"]
--   > exampleSystemLabeling 1 = U "a"
--
--   Then:
--
--   > decorate graph exampleSystem [] 0
--   > S [U "a", U "a*", U "d(0)"]
--
--   Explanation:
--
--   * Vertex 0 corresponds to "a*" and has a self-loop, so it appears
--     again during recursion; this is cut as U "d(0)".
--   * Vertex 1 is a leaf (atom "a"), so its decoration is simply U "a".
--   * The final result combines the label of 0 with the decorations of
--     its children.
decorate :: Graph -> Labeling String -> [Vertex] -> Vertex -> HFS String
decorate gr label visited v
    | v `elem` visited = U ("d(" ++ show v ++ ")")
    | null children    = label v
    | otherwise        = unionHFS (label v) (S childDecs)
    where
        children  = gr ! v
        visited'  = v : visited
        childDecs = map (decorate gr label visited') children

-- | Simplified decoration of each graph vertex
computeDecorationsShort :: LabGraph String -> Array Vertex (HFS String)
computeDecorationsShort (LabGraph gr label) = listArray (bounds gr) 
    [decorateShort gr label [] v | v <- indices gr]

-- | Simplified decoration of a vertex. Each decoration its just a string, such as d(v)

-- Example:
--
--   Consider the same system:
--
--   > exampleSystem =
--   >   [ Equation "a*" (SetOf [Expr "a", Ref "a*"]) ]
--   >
--   > refHFS = denoteSystem exampleSystem "a*"
--   > -- RefS 0 [RefU ("a",1), RefU ("a*",0)]
--   >
--   > graph = setToGraph refHFS
--   > -- array (0,1) [(0,[1,0]), (1,[])]
--   >
--   > exampleSystemLabeling :: Labeling String
--   > exampleSystemLabeling 0 = S [U "a", U "a*"]
--   > exampleSystemLabeling 1 = U "a"
--
--   Then:
--
--   > decorateShort graph exampleSystemLabeling [] 0
--   > S [U "a", U "a*", U "d(0)", U "d(1)"]
--
--   Explanation:
--
--   * Vertex 0 corresponds to "a*" and is visited first; its children
--     are not recursively expanded, but immediately replaced by
--     symbolic decorations d(v).
--
--   * Vertex 1 corresponds to the atom "a", which has no children, so
--     it contributes directly as U "a".
--
--   * Unlike 'decorate', no deep traversal occurs: each child is
--     represented only by its immediate symbolic form d(v), avoiding
--     recursive expansion entirely.
decorateShort :: Graph -> Labeling String -> [Vertex] -> Vertex -> HFS String
decorateShort gr label visited v
    | v `elem` visited = U ("d(" ++ show v ++ ")")
    | null children    = label v
    | otherwise =
            unionHFS (label v) (S (map d children))
    where
        children = gr ! v
        d x = U ("d(" ++ show x ++ ")")