{-
Module      : Hyperset.Types
Description : Molude responsible for main types for representing equation systems, sets, and graphs in ZFA
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Types where
import Data.Array ( Array )

-- *** Basic data synonyms
type Variable = String
type Label = String 
type Vertex = Int
type ID = Int

-- *** Data type for systems of equations
data SetExpr t = Ref Variable | Expr t | SetOf [SetExpr t] deriving (Show)
data Equation t = Equation Variable (SetExpr t) 
    deriving (Show)

type System t = [Equation t] 

-- *** Data type for sets, represented as Hereditary Finite Sets with 'ID'
-- 
-- It allows for circularity in sets
data RefHFS t = RefS ID [RefHFS t] | RefU (t, ID) 
    deriving (Show)

-- *** Data type for Hereditary Finite Sets 
data HFS t = S [HFS t] | U t 
    deriving (Eq, Show)

-- *** Data types for graphs and labeld graphs
-- 
-- Note that the labeling of each vertex is an 'HFS' set
type Graph = Array Vertex [Vertex]
type Edge = (Vertex, Vertex)
type Bounds = (Vertex, Vertex)

type Labeling a = Vertex -> HFS a 
data LabGraph n = LabGraph Graph (Labeling n) 