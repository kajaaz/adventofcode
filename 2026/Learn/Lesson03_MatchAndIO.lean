/-!
# Lesson 3: Pattern Matching, Recursion, `inductive` Types & `do` Notation (15–20 min)

Once you've solved Day 1, Day 2+ puzzles will often ask you to:
- Model domain objects (directions, instructions, grid cells, states)
- Walk through lists recursively or with pattern matching
- Write `IO` / imperative-looking code cleanly using `do` notation

In this lesson you will learn:
- `inductive` types (enums & algebraic data types)
- `match` expressions & structural recursion on `List`
- `do` notation (`let`, `let mut`, `for ... in ...`, `IO`)
-/

namespace Learn.Lesson03

-- ============================================================================
-- 1. Custom Data Types with `inductive` and `match`
-- ============================================================================

-- An `inductive` type defines a new type by listing ALL ways to build a value
-- of it (like an enum, except cases can also carry data — e.g. `Option` has
-- `| none` and `| some val`). Because the list of cases is closed, `match`
-- checks that you handled every case.
--
-- `deriving Repr, BEq` asks Lean to auto-generate two standard behaviors:
--   - `Repr`: how to display values in `#eval` / InfoView (like Python's `__repr__`)
--   - `BEq` ("Boolean Equality"): how to compare two values with `==`
inductive Direction where
  | north
  | south
  | east
  | west
  deriving Repr, BEq

-- When Lean already knows the type is `Direction`, you can write `.north`
-- instead of `Direction.north`.
def step (pos : Int × Int) (dir : Direction) : Int × Int :=
  match dir with
  | .north => (pos.1, pos.2 + 1)
  | .south => (pos.1, pos.2 - 1)
  | .east  => (pos.1 + 1, pos.2)
  | .west  => (pos.1 - 1, pos.2)

#guard step (0, 0) .north == (0, 1)
#guard step (2, 3) .west  == (1, 3)

-- ============================================================================
-- 2. Pattern Matching & Recursion on `List`
-- ============================================================================

-- `List` is itself an `inductive` type with two cases:
--   - `[]`      (empty list, 0 elements)
--   - `x :: xs` (a first element `x` glued onto the rest of the list `xs`)
--     `::` is pronounced "cons" (short for "construct").
--
-- For example, `[1, 3, 2]` is shorthand for `1 :: (3 :: (2 :: []))`.
--
-- You can even match two adjacent elements at once: `x :: y :: rest`!
-- On `[1, 3, 2, 5, 6]`, Lean binds `x = 1`, `y = 3`, `rest = [2, 5, 6]`,
-- and `y :: rest` is `[3, 2, 5, 6]` for the next recursive step.
-- Note: When defining a function directly with `| pattern => body` arms,
-- there is NO `:=` after the type signature!
--   - With `:=`    → Lean expects a single expression (e.g. `:= match xs with ...` or `:= sorry`)
--   - Without `:=` → Lean expects `| pattern => body` arms directly
def countIncreases : List Nat → Nat
  | []             => 0     -- 0 elements
  | [_]            => 0     -- 1 element (`_` = wildcard, value ignored)
  | x :: y :: rest =>       -- 2+ elements: compare `x` and `y`, then recurse
    (if y > x then 1 else 0) + countIncreases (y :: rest)

#guard countIncreases [1, 3, 2, 5, 6] == 3

-- ============================================================================
-- 3. `do` Notation & Local Mutability (`Id.run do`)
-- ============================================================================

-- Normally in Lean, a function body is a single immutable expression (no `for`
-- loops, no reassigning variables, no `return`).
--
-- `do` unlocks imperative-style multi-step blocks:
--   - `let mut total := 0` and `total := total + x` (local mutable variables)
--   - `for x in xs do ...` loops
--   - `return ...` (including early return)
--   - Sequencing `IO` actions with `←` (like `IO.FS.readFile` in `Main.lean`)
--
-- Why `Id.run do` instead of just `do`?
--   - Functions returning `IO ...` (like `main`) just use `:= do`.
--   - Pure functions returning `Nat` / `Bool` / etc. use `:= Id.run do`
--     ("run this `do` block as a pure computation").
--
-- This is especially handy when tracking 2+ state variables (like `pos` and
-- `total` in Day 2) where a `foldl` would get harder to read!
-- These two functions do the exact same thing:

-- Functional style (`foldl`):
def sumEvenNumbersFold (xs : List Nat) : Nat :=
  xs.foldl (fun total x => if x % 2 == 0 then total + x else total) 0

-- Imperative style (`Id.run do`):
def sumEvenNumbers (xs : List Nat) : Nat := Id.run do
  let mut total := 0
  for x in xs do
    if x % 2 == 0 then
      total := total + x
  return total

#guard sumEvenNumbersFold [1, 2, 3, 4, 5, 6] == 12
#guard sumEvenNumbers [1, 2, 3, 4, 5, 6] == 12

-- ============================================================================
-- EXERCISES (10 min)
-- Replace `sorry` with your solution, then uncomment the `#guard` tests!
-- ============================================================================

/-- Exercise 1: Return the opposite `Direction` (`north ↔ south`, `east ↔ west`). -/
def opposite (d : Direction) : Direction := Id.run do
  match d with
  | .north => .south
  | .south => .north
  | .east  => .west
  | .west  => .east

#guard opposite .north == .south
#guard opposite .east  == .west

/-- Exercise 2: Follow a list of `Direction`s starting from `(0, 0)` and return
    the final `(x, y)` position.
    Hint: Use `List.foldl step (0, 0) dirs` OR a `for` loop in `Id.run do`! -/
def walk (dirs : List Direction) : Int × Int := Id.run do
  let mut pos := (0, 0)
  for dir in dirs do
    pos := step pos dir
  return pos

#guard walk [.north, .north, .east, .south] == (1, 1)

/-- Exercise 3: Return `true` if every adjacent pair in `xs` is strictly increasing
    (i.e. `x < y` for all adjacent `x, y`).
    Hint: Delete `:=` when replacing `sorry` with direct pattern-matching arms:
    `| [] | [_] => true` and `| x :: y :: rest => ...`. -/
def isStrictlyIncreasing : List Nat → Bool
  | [] | [_] => true
  | x :: y :: rest => x < y && isStrictlyIncreasing (y :: rest)

#guard isStrictlyIncreasing [1, 3, 7, 10] == true
#guard isStrictlyIncreasing [1, 3, 3, 10] == false
#guard isStrictlyIncreasing [5] == true

end Learn.Lesson03
