# Hypersets Library

## A Haskell Library for Non-Well-Founded Set Theory: Implementation of a Basic Computational Pipeline.

This library provides a framework for exploring non-well-founded sets (also known as hypersets) through their logical modeling and computational representations. It is motivated by the Anti-Foundation Axiom (AFA), under which systems of equations admit unique solutions and every set can be represented as a labeled directed graph. 

## Pipeline description

The implemented pipeline connects three equivalent representations of hypersets: flat systems of equations, labeled directed graphs, and hereditarily finite sets with circular structure. It also includes a graph decoration procedure for reconstructing sets from graph representations. 

![Pipeline](images\general_utilities_types_functions.png)

---

## Mode of use 

From inside the `/hyperset_model` folder, execute the commands below:

```bash
cabal build all
cabal run hypersets
```

A interactive menu will be displayed, allowing you to choose from several example systems and observe how the pipeline progresses through each stage. The generated PNG files and graph decorations will be saved in the `/results` folder. 

For more information about how the pipeline works, it is recommended to start by reading the `Main` module and then exploring the functions referenced there.

If you want to generate the Haddock documentation, run the following command from inside the `/hyperset_model` folder:

```bash
cabal haddock all
```

---

## Conceptual background

For background, readers are encouraged to consult **Chapter 10** of _Vicious Circles_ written by Jon Barwise and Lawrence Moss, where the graph-theoretic interpretation of AFA is introduced. Other useful books about non-well-founded set theory are: 

- _The Liar: An Essay on Truth and Circularity_. Authors: Jon Barwise, John Etchemendy.
- _The Joy of Sets: Fundamentals of Contemporary Set Theory_. Author: Keith Devlin.
- _On Sets and Graphs: Perspectives on Logic and Combinatorics_. Authors: Eugenio G. Omodeo, Alberto Policriti and Alexandru I. Tomescu.

Typical use cases include experimentation with self-referential and circular systems, as well as the computational exploration of hyperset structures. Examples of this kind of exploration can be found in 

- _Vicious circles_ and _The Liar_, mentioned above.
- _The Philosophical Computer: Exploratory Essays in Philosophical Computer Modeling_. Authors: Gary R. Mar, Patrick Grim and Paul St. Denis.

## Related work

For inspiration on the exploratory and philosophic applications of this library, see my Master's thesis project `strangelooplab`: https://github.com/rocio-perez-sbarato/strangelooplab