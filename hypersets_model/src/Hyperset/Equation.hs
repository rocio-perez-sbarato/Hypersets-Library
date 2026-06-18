{-|
Module      : Hyperset.Equation
Description : Module responsible for auxiliary functions operating on the `Equation` type
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Equation where 

import Hyperset.Types
    ( System, SetExpr, Equation(Equation), Variable ) 

-- | Builds a dictionary mapping each variable to its defining expression.
--
--   The system is transformed into an association list by extracting
--   each equation (variable, expression pair).

--   Example:
--
--   > exampleSystem =
--   >   [ Equation "a*" (SetOf [Expr "a", Ref "a*"]) ]
--   >
--   > buildDict exampleSystem
--   > [ ("a*", SetOf [Expr "a", Ref "a*"]) ]
buildDict :: System t -> [(Variable, SetExpr t)]
buildDict system = [(v, e) | Equation v e <- system]