{-|
Module      : Hyperset.DenoteSystem
Description : Module responsible for conversion from the `System` data type to the `HFS` data type with a root variable
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.DenoteSystem where 
import Hyperset.Types
    ( System, SetExpr(..), Vertex, HFS, RefHFS(..), Label, Variable )
import Hyperset.Operations ( justHereditary )
import Hyperset.Vertex ( buildVertexMap, lookupList )
import Hyperset.Equation ( buildDict )
import System.IO.Unsafe () 

-- | Converts a system of equations into a Hereditary Finite Set ('HFS')
-- representation rooted at a given variable. It does that by removing all 'ID' from the 'RefHFS' produced by 'denoteSystem' 
systemToHFS :: System String -> String -> HFS String
systemToHFS system rootVar = justHereditary (denoteSystem system rootVar)

-- | Given a system of equations and a root variable, constructs the
-- corresponding hereditary finite set representation in 'RefHFS'.
--
-- This function:
--      * builds a vertex map assigning a unique graph node to each variable,
--      * builds a dictionary mapping variables to their defining expressions,
--      * retrieves the root variable information,
--      * invokes 'convertExpr' to recursively traverse the system.
--
-- 'convertExpr' unfolds 'SetOf' expressions into 'RefS' nodes, translates
-- atomic expressions ('Expr') into urelements ('RefU'), and follows
-- references ('Ref') while avoiding infinite recursion by keeping track
-- of visited and expanded variables.

-- Example:
--
-- > exampleSystem = [Equation "a*" (SetOf [Expr "a", Ref "a*"])]
-- > denoteSystem exampleSystem "a*"
-- > RefS 0 [RefU ("a",1), RefU ("a*",0)]
denoteSystem 
    :: System String -- System
    -> String -- Root variable
    -> RefHFS String -- Resulting set
denoteSystem system rootVar =
    let vmap = buildVertexMap system 
        dict = buildDict system
        id = lookupList rootVar dict
        v = lookupList rootVar vmap
    in convertExpr vmap dict [] [] 0 (rootVar, v) id

-- | Recursively translates a system of set expressions into a 'RefHFS'
-- structure.
--
-- The conversion rules are:
--
--      * 'SetOf' expressions become set nodes ('RefS').
--      * 'Expr' expressions become urelements ('RefU').
--      * 'Ref' expressions recursively expand the referenced variable.
--
-- To avoid infinite recursion, the function keeps track of:
--
--      * 'visited' variables, which have already been unfolded through a
--        'Ref' edge.
--      * 'expanded' variables, whose set representation has already been
--        constructed along the current path.
convertExpr
    :: [(String, Vertex)]            -- Variable to vertex map
    -> [(Variable, SetExpr String)]  -- Dictionary Variable -> SetExpr
    -> [Variable]                    -- Visited variables
    -> [Variable]                    -- Expanded variables
    -> Int                           -- Expr count
    -> (Label, Vertex)               -- Context
    -> SetExpr String                -- Expression to convert
    -> RefHFS String                 -- Converted expression

-- SetOf case
--
--      * If the set has already been expanded along the current path,
--      recursion is cut and a 'RefU' reference is produced.
--      * Otherwise, the set is marked as expanded and all its members
--      are recursively converted.
--      * The resulting graph node is a 'RefS' containing the converted
--      representations of its members.
convertExpr vmap dict visited expanded n (label, vertex) (SetOf exprs)
    | label `elem` expanded = RefU (label, vertex)
    | otherwise =
        let newExpanded = label : expanded
            convertedChildren = map (\e -> convertExpr vmap dict visited newExpanded n (label, vertex) e) exprs
        in RefS vertex convertedChildren

-- Expr case
--
--      * The atom label is looked up in the vertex mapping.
--      * The result is represented as a 'RefU' node.
convertExpr vmap _ _ _ _ _ (Expr t) =
    let v = lookupList t vmap
    in RefU (t, v)

-- Ref case
--
--      * If the referenced variable has already been visited, the variable is represented as a 'RefU' node.
--      For simplicity, each variable is unfolded only once.
--      * Otherwise, the variable definition is retrieved from the equation
--      system and expanded recursively.
--      * The variable is added to the list of visited variables before
--      continuing the conversion.
convertExpr vmap dict visited expanded n _ (Ref var)
    | var `elem` visited =
        let v = lookupList var vmap
        in RefU (var, v)
    | otherwise =
        case lookupList var dict of
            SetOf es ->
                let v = lookupList var vmap
                    newVisited = var : visited
                in convertExpr vmap dict newVisited expanded n (var, v) (SetOf es)