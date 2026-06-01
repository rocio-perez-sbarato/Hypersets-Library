# Hypersets-Library
A Haskell Library for Non-Well-Founded Set Theory: Implementation of a Basic Computational Pipeline.

This library provides a framework for exploring non-well-founded sets (also known as hypersets) through their logical modeling and computational representations. It is motivated by the Anti-Foundation Axiom (AFA), under which systems of equations admit unique solutions and every set can be represented as a labeled directed graph. 

The implemented pipeline connects three equivalent representations of hypersets: flat systems of equations, labeled directed graphs, and hereditarily finite sets with circular structure. It also includes a graph decoration procedure for reconstructing sets from graph representations. 

![Pipeline](images\general_utilities_types_functions.png)

For background, readers are encouraged to consult **Chapter 10** of _Vicious Circles_ written by Jon Barwise and Lawrence Moss, where the graph-theoretic interpretation of AFA is introduced. Other useful books about non-well-founded set theory are: 

- The Liar: An Essay on Truth and Circularity. Jon Barwise, John Etchemendy.
- The Joy of Sets: Fundamentals of Contemporary Set Theory. Keith Devlin.
- On Sets and Graphs: Perspectives on Logic and Combinatorics. Eugenio G. Omodeo , Alberto Policriti and Alexandru I. Tomescu.

Typical use cases include experimentation with self-referential and circular systems, as well as the computational exploration of hyperset structures. Examples of this kind of explorations can be found in 

- Vicious circles and The Liar, mentioned above.
- The Philosophical Computer: Exploratory Essays in Philosophical Computer Modeling, written by Gary R. Mar, Patrick Grim and Paul St. Denis.

For inspiration, see my Master's thesis project `strangelooplab`: https://github.com/rocio-perez-sbarato/strangelooplab.