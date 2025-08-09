# Sudoku Solver in Haskell
#Name: Johnny Vo

## Overview
This is my final project for this course. 
It is a fully functional Sudoku solver written in Haskell, designed to demonstrate concepts such as immutability, pure functions, recursion, and heuristic search.

The program can solve a built-in puzzle or read puzzles from a text file.  
It uses constraint propagation to eliminate impossible values and the Minimum Remaining Values (MRV) heuristic to choose the next move, making the backtracking search faster.

---

## Features
- Pure, immutable data structures
- Recursion for search and backtracking
- Constraint propagation for candidate elimination
- MRV heuristic to speed up solving
- Reads puzzles from files or uses a built-in example

---

## How to Run

### 1. Compile

ghc --make Sudoku.hs -o sudoku

### 2. Run (with example)

./sudoku

### 3. Run (with puzzle.txt)
