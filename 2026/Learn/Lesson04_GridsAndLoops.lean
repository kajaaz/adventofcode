/-!
# Lesson 4: 2D Grids (`Array`) & Range Loops (10–15 min)

Grid puzzles are an Advent of Code classic (starting with Day 3: *Foggy Forest*!).

In this lesson you will learn:
- Parsing a multi-line map into a 2D `Array (Array Char)`
- Indexing into an `Array` (`arr[i]?` vs `arr[i]!`)
- Range loops in `Id.run do`: `for i in [:n] do` and `for d in [1:n] do`
-/

namespace Learn.Lesson04

-- ============================================================================
-- 1. Building a 2D Grid (`Array (Array Char)`)
-- ============================================================================

-- What is `Array (Array Char)`?
-- It is a 2D grid (an array of rows, where each row is an array of characters):
--   - `'#'`               : `Char`                 (a single character)
--   - `#['#', '.', '#']`  : `Array Char`           (one row)
--   - `#[                 : `Array (Array Char)`   (a 2D grid of rows)
--        #['#', '.', '#'],  -- row 0
--        #['.', '.', '.'],  -- row 1
--        #['#', '.', '#']   -- row 2
--      ]`
--
-- Why `Array` instead of `List`?
-- `List` walks from the start to reach index `i` (slow on a 140×140 grid),
-- while `Array` jumps straight to `grid[r]![c]!` in O(1) time.
-- (Parentheses are needed so Lean nests `Array` inside `Array`.)
--
-- To turn a multi-line map into `Array (Array Char)`:
--   1. Split on `"\n"` and trim each line
--   2. Drop empty lines (`.filter (fun s => !s.isEmpty)`)
--   3. Convert each `String` to `Array Char` via `.toList.toArray`
--   4. Convert the outer `List` to an `Array` via `.toArray`

def sampleMap : String :=
"#.#
...
#.#"

def parseGrid (input : String) : Array (Array Char) :=
  let lines := (input.splitOn "\n").map (fun l => l.trimAscii.toString)
  let nonEmpty := lines.filter (fun l => !l.isEmpty)
  (nonEmpty.map (fun l => l.toList.toArray)).toArray

def sampleGrid : Array (Array Char) := parseGrid sampleMap

#guard sampleGrid.size == 3
#guard sampleGrid[0]!.size == 3

-- ============================================================================
-- 2. Indexing: `arr[i]?` (safe) vs `arr[i]!` (panics if out of bounds)
-- ============================================================================

-- `arr[i]?` returns `Option α` — `none` if `i` is out of bounds:
#guard sampleGrid[0]? != none
#guard sampleGrid[99]? == none

-- `arr[i]!` returns the element directly (requires `Inhabited α`, panics if out of bounds):
#guard sampleGrid[0]![0]! == '#'
#guard sampleGrid[1]![1]! == '.'

-- Safe 2D lookup helper using `match`:
def getChar? (grid : Array (Array Char)) (r c : Nat) : Option Char :=
  match grid[r]? with
  | some row => row[c]?
  | none     => none

#guard getChar? sampleGrid 0 2 == some '#'
#guard getChar? sampleGrid 10 0 == none

-- ============================================================================
-- 3. Range Loops in `Id.run do`
-- ============================================================================

-- `[:n]`     is the range `0, 1, ..., n - 1`
-- `[a:b]`    is the range `a, a + 1, ..., b - 1` (exclusive of `b`!)
def sumRange (n : Nat) : Nat := Id.run do
  let mut total := 0
  for i in [:n] do
    total := total + i
  return total

#guard sumRange 5 == 0 + 1 + 2 + 3 + 4

def sumFromOneTo (n : Nat) : Nat := Id.run do
  let mut total := 0
  for i in [1:n + 1] do
    total := total + i
  return total

#guard sumFromOneTo 4 == 1 + 2 + 3 + 4

-- ============================================================================
-- EXERCISES (5-10 min)
-- Replace `sorry` with your solution, then uncomment the `#guard` tests!
-- ============================================================================

/-- Exercise 1: Return `true` if `(r, c)` is in bounds AND equals `'#'`, else `false`.
    Hint: `getChar? grid r c == some '#'` -/
def isHash (grid : Array (Array Char)) (r c : Nat) : Bool :=
  getChar? grid r c == some '#'

#guard isHash sampleGrid 0 0 == true
#guard isHash sampleGrid 1 1 == false
#guard isHash sampleGrid 99 99 == false

/-- Exercise 2: Count how many `'#'` characters are in the entire 2D `grid`.
    Hint: Nested `for r in [:grid.size] do` and `for c in [:grid[r]!.size] do`. -/
def countHashes (grid : Array (Array Char)) : Nat := Id.run do
  let mut count := 0
  for r in [:grid.size] do
    for c in [:grid[r]!.size] do
      if getChar? grid r c == some '#' then
        count := count + 1
  return count

#guard countHashes sampleGrid == 4

/-- Exercise 3: Count how many pairs `(r, d)` satisfy `0 <= r < n` and `1 <= d`
    and `r + d < n` (this is the exact loop shape you need for Day 3!). -/
def countPairs (n : Nat) : Nat := Id.run do
  let mut count := 0
  for r in [:n] do
    for d in [1:n] do
      if r + d < n then
        count := count + 1
  return count

#guard countPairs 4 == 6   -- (0,1),(0,2),(0,3),(1,1),(1,2),(2,1)

-- Once these pass, you're ready to solve `day3/Day03.lean`!

end Learn.Lesson04
