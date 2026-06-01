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

-- | Builds the variable -> expression dictionary.
-- 
-- To put it simply, it compacts the equations in a list of tuples.
buildDict :: System t -> [(Variable, SetExpr t)]
buildDict system = [(v, e) | Equation v e <- system]