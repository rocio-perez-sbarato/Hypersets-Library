{-|
Module      : Hyperset.Examples
Description : Module containing examples of equation systems, labelings, and their solution sets
Copyright   : (c) Rocío Perez Sbarato, 2026
License     : MIT
Maintainer  : rocio.perez.sbarato@mi.unc.edu.ar
Stability   : experimental
Portability : portable
-}

module Hyperset.Examples where
import Hyperset.Types
    ( Equation(Equation),
        HFS(U, S),
        Labeling,
        SetExpr(Expr, Ref, SetOf),
        System,
        RefHFS(RefS, RefU) ) 

{- |
= Pipeline Representation Examples

A couple of examples of systems and labelings that are used as inputs in the Main function, 
together with the sets and graphs produced by 'denoteSystem' and 'setToGraph'.

== Note

Labelings can be divided into two categories: transitive labelings and
simple labelings. Their main differences are summarized below:

* __Simple__: This labeling makes explicit the correspondence between a
    hereditary graph and its associated system of equations by labeling
    each vertex with the name of the variable it represents.

* __Transitive__: This labeling makes the set-theoretic interpretation
    of the graph explicit. Each vertex of the hereditary graph of a set
    @a@ is labeled with the corresponding element of the transitive
    closure of @a@, including atoms.

    Since graphs in this library encode the inverse membership relation,
    the resulting labels directly reveal the subsets and atoms represented
    by each vertex in the structure.
-}

-- *** Example of a mutually referential system
mutualRef :: System String
mutualRef =
    [ Equation "X" (SetOf [Ref "Y"])
    , Equation "Y" (SetOf [Ref "X"])
    ]

mutualRefLabeling :: Labeling String
mutualRefLabeling 0 = U "X"
mutualRefLabeling 1 = U "Y"
mutualRefLabeling _ = U "???"

-- *** Example representing @X = {X}@
omega :: System String
omega = [ Equation "X" (SetOf [Ref "X"]) ]

omegaSet :: RefHFS String
omegaSet = RefS 0 [RefU ("X",0)]

omegaLabeling :: Labeling String
omegaLabeling 0 = U "X"
omegaLabeling _ = U "???"

-- *** Example of a system with Omega as a subgraph
omega2 :: System String
omega2 = [ Equation "X" (SetOf [Ref "Y"]),
        Equation "Y" (SetOf [Ref "Y"])]

omegaSet2 :: RefHFS String
omegaSet2 = RefS 0 [RefS 1 [RefU ("Y",1)]]

omegaLabeling2 :: Labeling String
omegaLabeling2 0 = U "X"
omegaLabeling2 1 = U "Y"
omegaLabeling2 _ = U "???"

-- *** Example of a system with Omega as a subgraph
omega3 :: System String
omega3 = [ Equation "a*" (SetOf [Expr "a", Ref "a*"]) ]

omega3Set :: RefHFS String 
omega3Set = RefS 0 [RefU ("a",1), RefU ("a*",0)]

omega3Labeling:: Labeling String
omega3Labeling 0 = S [U "a",U "a*"]
omega3Labeling 1 = U "a"
omega3Labeling _ = U "???"

-- *** Example of a well-founded system with two variables
wellFoundedSystem :: System String
wellFoundedSystem =
    [ Equation "A" (SetOf [Expr "C", Ref "B"])
    , Equation "B" (SetOf [Expr "C"])
    ]

wellFoundedSet :: RefHFS String 
wellFoundedSet = RefS 0 [RefU ("C",2),RefS 1 [RefU ("C",2)]]

wellFoundedLabeling :: Labeling String
wellFoundedLabeling 0 = U "A"
wellFoundedLabeling 1 = U "B" 
wellFoundedLabeling 2 = U "C"
wellFoundedLabeling _ = U "???"

transitiveClosureWellFoundedLabeling :: Labeling String
transitiveClosureWellFoundedLabeling 0 = S [U "C", S [U "C"]] 
transitiveClosureWellFoundedLabeling 1 = S [U "C"]  
transitiveClosureWellFoundedLabeling 2 = U "C"
transitiveClosureWellFoundedLabeling _ = U "???" 

-- *** Example of a well-founded system with three variables
wellFounded2System =
    [ Equation "X" (SetOf [Ref "Y", Expr "Hola"])
    , Equation "Y" (SetOf [Ref "Z", Expr "Chau"])  
    , Equation "Z" (SetOf [Expr "3", Expr "5"])
    ]

wellFounded2Set :: RefHFS String 
wellFounded2Set = RefS 0 [RefS 1 [RefS 2 [RefU ("3",5),RefU ("5",6)],RefU ("Chau",4)],RefU ("Hola",3)]

wellFounded2Labeling :: Labeling String
wellFounded2Labeling 0 = U "X"
wellFounded2Labeling 1 = U "Y"
wellFounded2Labeling 2 = U "Z"
wellFounded2Labeling 3 = U "Hola"
wellFounded2Labeling 4 = U "Chau"
wellFounded2Labeling 5 = U "3"
wellFounded2Labeling 6 = U "5"
wellFounded2Labeling _ = U "???"

transitiveClosureWellFounded2Labeling :: Labeling String
transitiveClosureWellFounded2Labeling 0 = S [S [S [U "3",U "5"],U "Chau"],U "Hola"]
transitiveClosureWellFounded2Labeling 1 = S [S [U "3",U "5"], U "Chau"]
transitiveClosureWellFounded2Labeling 2 = S [U "3",U "5"]
transitiveClosureWellFounded2Labeling 3 = U "Hola"
transitiveClosureWellFounded2Labeling 4 = U "Chau"
transitiveClosureWellFounded2Labeling 5 = U "3"
transitiveClosureWellFounded2Labeling 6 = U "5"
transitiveClosureWellFounded2Labeling _ = U "???"

-- *** Example of a non-well-founded system with three variables
nonWellFoundedSystem :: System String
nonWellFoundedSystem =
    [ Equation "X" (SetOf [Ref "Y", Ref "Z"])
    , Equation "Y" (SetOf [Expr "0"])
    , Equation "Z" (SetOf [Expr "0", Ref "X"])
    ]

nonWellFoundedSet :: RefHFS String 
nonWellFoundedSet = RefS 0 [RefS 1 [RefU ("0",3)],RefS 2 [RefU ("0",3),RefU ("X",0)]]

nonWellFoundedLabeling :: Labeling String
nonWellFoundedLabeling 0 = U "X"
nonWellFoundedLabeling 1 = U "Y"
nonWellFoundedLabeling 2 = U "Z"
nonWellFoundedLabeling 3 = U "0"
nonWellFoundedLabeling _ = U "???"

transitiveClosureNonWellFoundedLabeling :: Labeling String
transitiveClosureNonWellFoundedLabeling 0 = S [S [U "0"],S [U "0",U "X"]]
transitiveClosureNonWellFoundedLabeling 1 = S [U "0"]
transitiveClosureNonWellFoundedLabeling 2 = S [U "0",U "X"]
transitiveClosureNonWellFoundedLabeling 3 = U "0"
transitiveClosureNonWellFoundedLabeling _ = U "???"

-- *** Example of a non-well-founded system with an indirect reference cycle
nonWellFounded2System :: System String
nonWellFounded2System =
    [ Equation "X" (SetOf [Ref "Z", Ref "Y"])
    , Equation "Y" (SetOf [Ref "V"])
    , Equation "V" (SetOf [Ref "U"])  
    , Equation "U" (SetOf [Ref "X"])
    , Equation "Z" (SetOf [Expr "W", Ref "Y"])
    ]

nonWellFounded2Set :: RefHFS String 
nonWellFounded2Set = RefS 0 [RefS 4 [RefU ("W",5),RefS 1 [RefS 2 [RefS 3 [RefU ("X",0)]]]],RefS 1 [RefS 2 [RefS 3 [RefU ("X",0)]]]]

nonWellFounded2Labeling :: Labeling String
nonWellFounded2Labeling 0 = U "X"
nonWellFounded2Labeling 1 = U "Y"
nonWellFounded2Labeling 2 = U "V"
nonWellFounded2Labeling 3 = U "U"
nonWellFounded2Labeling 4 = U "Z"
nonWellFounded2Labeling 5 = U "W"
nonWellFounded2Labeling _ = U "???"

-- *** Example of a non-well-founded system with mutual reference
nonWellFounded3System :: System String
nonWellFounded3System =
    [ Equation "A" (SetOf [Ref "B", Ref "C"])
    , Equation "B" (SetOf [Expr "Hola", Expr "Che", Ref "C"])
    , Equation "C" (SetOf [Expr "Chau", Expr "Che", Ref "B"])  
    ]

nonWellFounded3Set :: RefHFS String 
nonWellFounded3Set = RefS 0 [RefS 1 [RefU ("Hola",3),RefU ("Che",5),RefS 2 [RefU ("Chau",4),RefU ("Che",5),RefU ("B",1)]],RefS 2 [RefU ("Chau",4),RefU ("Che",5),RefS 1 [RefU ("Hola",3),RefU ("Che",5),RefU ("C",2)]]]

nonWellFounded3Labeling :: Labeling String
nonWellFounded3Labeling 0 = U "A"
nonWellFounded3Labeling 1 = U "B"
nonWellFounded3Labeling 2 = U "C"
nonWellFounded3Labeling 3 = U "Hola"
nonWellFounded3Labeling 4 = U "Che"
nonWellFounded3Labeling 5 = U "Chau"
nonWellFounded3Labeling _ = U "???"

transitiveClosureNonWellFounded3Labeling :: Labeling String
transitiveClosureNonWellFounded3Labeling 0 = S [S [U "Hola",U "Che", S [U "Chau",U "Che",U "B"]],S [U "Chau",U "Che",S [U "Hola",U "Che",U "C"]]]
transitiveClosureNonWellFounded3Labeling 1 = S [U "Hola",U "Che",S [U "Chau",U "Che",U "B"]]
transitiveClosureNonWellFounded3Labeling 2 = S [U "Chau",U "Che",S [U "Hola",U "Che",U "C"]]
transitiveClosureNonWellFounded3Labeling 3 = U "Hola"
transitiveClosureNonWellFounded3Labeling 4 = U "Che"
transitiveClosureNonWellFounded3Labeling 5 = U "Chau"
transitiveClosureNonWellFounded3Labeling _ = U "???"

-- *** Example of a non-well-founded system with an indirect self-reference
nonWellFounded4System :: System String
nonWellFounded4System =
    [ Equation "Z" (SetOf [Ref "X", Ref "Y"])
    , Equation "X" (SetOf [Expr "Hola", Ref "Y"])
    , Equation "Y" (SetOf [Expr "Chau", Ref "Z"])  
    ]

nonWellFounded4Set :: RefHFS String 
nonWellFounded4Set = RefS 0 [RefS 1 [RefU ("Hola",3),RefS 2 [RefU ("Chau",4),RefU ("Z",0)]],RefS 2 [RefU ("Chau",4),RefU ("Z",0)]]

nonWellFounded4Labeling :: Labeling String
nonWellFounded4Labeling 0 = U "Z"
nonWellFounded4Labeling 1 = U "X"
nonWellFounded4Labeling 2 = U "Y"
nonWellFounded4Labeling 3 = U "Hola"
nonWellFounded4Labeling 4 = U "Chau"
nonWellFounded4Labeling _ = U "???"

transitiveClosureNonWellFounded4Labeling :: Labeling String
transitiveClosureNonWellFounded4Labeling 0 = S [S [U "Hola",S [U "Chau",U "Z"]],S [U "Chau",U "Z"]]
transitiveClosureNonWellFounded4Labeling 1 = S [U "Hola",S [U "Chau",U "Z"]]
transitiveClosureNonWellFounded4Labeling 2 = S [U "Chau",U "Z"]
transitiveClosureNonWellFounded4Labeling 3 = U "Hola"
transitiveClosureNonWellFounded4Labeling 4 = U "Chau"
transitiveClosureNonWellFounded4Labeling _ = U "???"

-- *** Example of a non-well-founded system where all variables participate in cycles
nonWellFounded5System :: System String 
nonWellFounded5System =
    [ Equation "X" (SetOf [Ref "X", Ref "Y"])
    , Equation "Y" (SetOf [Expr "A", Expr "B", Ref "Y", Ref "Z"])
    , Equation "Z" (SetOf [Ref "Z", Ref "X", Ref "Y"])  
    ]

nonWellFounded5Set :: RefHFS String 
nonWellFounded5Set = RefS 0 [RefU ("X",0),RefS 1 [RefU ("A",3),RefU ("B",4),RefU ("Y",1),RefS 2 [RefU ("Z",2),RefU ("X",0),RefU ("Y",1)]]] 

nonWellFounded5Labeling :: Labeling String
nonWellFounded5Labeling 0 = U "X"
nonWellFounded5Labeling 1 = U "Y"
nonWellFounded5Labeling 2 = U "Z"
nonWellFounded5Labeling 3 = U "A"
nonWellFounded5Labeling 4 = U "B"
nonWellFounded5Labeling _ = U "???"

-- *** Example representing a non-well-founded order pair of order pairs
pairSystem :: System String
pairSystem =
    [ Equation "q"    (SetOf [Ref "X", Ref "Y"])
    , Equation "X"    (SetOf [Expr "E"])
    , Equation "Y"    (SetOf [Ref "X", Ref "Z"])
    , Equation "Z"    (SetOf [Ref "U", Ref "V"])    
    , Equation "V"    (SetOf [Ref "q"])
    , Equation "U"    (SetOf [Ref "V", Ref "W"])
    , Equation "W"    (SetOf [Expr "0"])
    ]

pairSet :: RefHFS String
pairSet = RefS 0 [RefS 1 [RefU ("E",7)],RefS 2 [RefS 1 [RefU ("E",7)],RefS 3 [RefS 5 [RefS 4 [RefU ("q",0)],RefS 6 [RefU ("0",8)]],RefS 4 [RefU ("q",0)]]]]

transitiveClosurePairLabeling :: Labeling String
transitiveClosurePairLabeling 0 = S [S  [U "E"],S [S [U "E"],S [S [S [U "q"],S [U "0"]],S [U "q"]]]]
transitiveClosurePairLabeling 1 = S [U "E"]
transitiveClosurePairLabeling 2 = S [S [U "E"],S [S [S [U "q"],S [U "0"]],S [U "q"]]]
transitiveClosurePairLabeling 3 = S [S [S [U "q"],S [U "0"]],S [U "q"]]
transitiveClosurePairLabeling 4 = S [U "q"]
transitiveClosurePairLabeling 5 = S [S [U "q"],S [U "0"]]
transitiveClosurePairLabeling 6 = S [U "0"]
transitiveClosurePairLabeling 7 = U "E"
transitiveClosurePairLabeling 8 = U "0"
transitiveClosurePairLabeling _ = U "???"

pairLabeling :: Labeling String
pairLabeling 0 = U "Q"
pairLabeling 1 = U "X"
pairLabeling 2 = U "Y"
pairLabeling 3 = U "Z"
pairLabeling 4 = U "V"
pairLabeling 5 = U "U"
pairLabeling 6 = U "W"
pairLabeling 7 = U "E"
pairLabeling 8 = U "0"
pairLabeling _ = U "???"