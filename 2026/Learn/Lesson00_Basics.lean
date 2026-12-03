/-!
# Lesson 0: Lean 4 Basics (15 min)

Welcome to Lean 4!
This module is designed for **15–20 minutes a day** as you solve Advent of Code 2026.

## Suggested 15-20 min/day roadmap
- **Session 1**: `Lesson00_Basics.lean` (this file) — values, types, functions, `#eval`, `#guard`
- **Session 2**: `Lesson01_ListsParsing.lean` — `List`, `Option`, splitting strings & parsing numbers
- **Session 3**: `Lesson02_CountingSort.lean` — `Std.HashMap`, `Array`, sorting, pipelines
- **Session 4**: Solve `day1/Day01.lean` Part 1 (and Part 2!) using `lake exe aoc 1`
- **Session 5**: `Lesson03_MatchAndIO.lean` — pattern matching, recursion, `inductive`, `do` / `IO`
- **Session 6**: Solve `day2/Day02.lean`!

## How to use these lessons
1. Open this file in Cursor / VS Code (with the **lean4** extension installed for live InfoView).
2. Read the short notes and hover over `#eval` / `#check` lines to see results.
3. Replace each `sorry` with your own implementation.
4. Uncomment the `-- #guard ...` lines below each exercise to verify your answer!
   You can also check from the terminal inside `2026/`:
   `lake env lean Learn/Lesson00_Basics.lean`
-/

namespace Learn.Lesson00

-- ============================================================================
-- 1. Values, Types, and `def`
-- ============================================================================

-- Lean is a statically typed functional language.
-- You define named values with `def name : Type := value`.
def year : Nat := 2026          -- `Nat` = natural numbers (0, 1, 2, ...)
def temp : Int := -12           -- `Int` = signed integers (..., -2, -1, 0, 1, ...)
def greeting : String := "Ho!"  -- `String` = UTF-8 text
def isReady : Bool := true      -- `Bool` = `true` or `false`

-- `#check` tells you the type of an expression.
#check year
#check greeting

-- `#eval` evaluates an expression and shows the output in the InfoView / terminal.
#eval year + 1
#eval s!"Advent of Code {year}!" -- `s!"..."` is string interpolation.

--`#guard` checks a boolean expression at compile time (like an inline unit test!).
#guard year == 2026
#guard 2 + 2 == 4

-- ============================================================================
-- 2. Functions
-- ============================================================================

-- Functions take typed parameters in parentheses and return a value.
-- No `return` keyword is needed: the last expression IS the return value.
def addOne (n : Nat) : Nat :=
  n + 1

-- Function application uses spaces, NOT parentheses: `addOne 5` (not `addOne(5)`).
#guard addOne 5 == 6

-- Multiple parameters:
def multiplyThree (a b c : Nat) : Nat :=
  a * b * c

#guard multiplyThree 76 57 43 == 186276

-- Local bindings with `let` and conditionals with `if ... then ... else ...`:
def absDiff (a b : Nat) : Nat :=
  if a >= b then
    a - b
  else
    b - a

#guard absDiff 10 3 == 7
#guard absDiff 3 10 == 7

-- Careful with `Nat` subtraction in Lean!
-- On `Nat`, subtraction saturates at 0: `3 - 10 == 0` (it never goes negative).
#guard (3 : Nat) - 10 == 0

-- ============================================================================
-- 3. Anonymous functions (lambdas) & pipe operator `|>`
-- ============================================================================

-- `fun x => ...` defines an inline function.
-- `x |> f` means `f x` — super handy for chaining Advent of Code transformations!
#guard (5 |> addOne |> fun x => x * 2) == 12

-- ============================================================================
-- EXERCISES (5-10 min)
-- Replace `sorry` with your solution, then uncomment the `#guard` tests!
-- ============================================================================

/-- Exercise 1: Return `n * 2`. -/
def double (n : Nat) : Nat :=
  n * 2

#guard double 0 == 0
#guard double 21 == 42

/-- Exercise 2: Return `true` if `n` is even (`n % 2 == 0`). -/
def isEven (n : Nat) : Bool :=
  n % 2 == 0

#guard isEven 4 == true
#guard isEven 7 == false

/-- Exercise 3: Return the larger of two `Nat`s. -/
def maxNat (a b : Nat) : Nat :=
  if a >= b then
    a
  else
    b

#guard maxNat 10 25 == 25
#guard maxNat 99 12 == 99

/-- Exercise 4: Compute `a * b + c` using a `let` binding for the product. -/
def mulAdd (a b c : Nat) : Nat :=
  let product := a * b
  product + c

#guard mulAdd 3 4 5 == 17

end Learn.Lesson00
