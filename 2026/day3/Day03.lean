/-!
# Advent of Code 2026 — Day 3: Foggy Forest

## Part 1 Summary
Given a 2D grid of trees (`#`) and ground (`.`):
Count the number of **grid-aligned squares** whose **four corners** are all trees (`#`).

A grid-aligned square is uniquely identified by:
- top-left corner `(r, c)`
- side length `d >= 1`
Its four corners are:
  `(r, c)`, `(r, c + d)`, `(r + d, c)`, `(r + d, c + d)`.

## Workflow
1. Fill in `parseGrid`, `isTree`, `countSquares`, and `solvePart1`.
2. Uncomment the `#guard` tests to check all puzzle examples (`1`, `2`, `5`, `30`).
3. Run on `2026/day3/input.txt` from `2026/`:
   ```
   lake exe aoc 3
   ```
-/

namespace Day03

def exampleOne : String :=
"#...#
.....
.....
.....
#...#"

def exampleTwo : String :=
"#..#
.##.
.##.
#..#"

def exampleFive : String :=
"#.#.#
.....
#.#.#
.....
#.#.#"

def exampleThirty : String :=
"#####
#####
#####
#####
#####"

/-- Step 1: Parse the raw map string into a 2D `Array (Array Char)` (ignoring empty lines).
    Hint (from Lesson 4):
    split on `"\n"`, `.map (fun l => l.trimAscii.toString)`, `.filter (fun l => !l.isEmpty)`,
    `.map (fun l => l.toList.toArray)`, `.toArray`. -/
def parseGrid (input : String) : Array (Array Char) := Id.run do
  ((((input.splitOn "\n").map (fun l => l.trimAscii.toString)).filter (fun l => !l.isEmpty)).map (fun l => l.toList.toArray)).toArray

#guard (parseGrid exampleOne).size == 5
#guard (parseGrid exampleOne)[0]!.size == 5

/-- Step 2: Return `true` if `(r, c)` is inside `grid` and contains `'#'`.
    Hint: Check `grid[r]?` then `row[c]?` (or `r < grid.size && c < grid[r]!.size && grid[r]![c]! == '#'`). -/
def isTree (grid : Array (Array Char)) (r c : Nat) : Bool :=
  r < grid.size && c < grid[r]!.size && grid[r]![c]! == '#'

#guard isTree (parseGrid exampleOne) 0 0 == true
#guard isTree (parseGrid exampleOne) 0 1 == false
#guard isTree (parseGrid exampleOne) 99 99 == false

/-- Step 3: Count all grid-aligned squares with `#` at all 4 corners.
    Hint:
    - Let `rows := grid.size` and `cols := if rows == 0 then 0 else grid[0]!.size`.
    - Loop `for r in [:rows] do` and `for c in [:cols] do`:)
      - Skip early if `!(isTree grid r c)` (`continue`)!
      - Let `maxD := min (rows - 1 - r) (cols - 1 - c)`.
      - Loop `for d in [1:maxD + 1] do`:
        if `isTree grid r (c + d) && isTree grid (r + d) c && isTree grid (r + d) (c + d)`
        then increment `count`! -/
def countSquares (grid : Array (Array Char)) : Nat := Id.run do
  let rows := grid.size
  let cols := if rows == 0 then 0 else grid[0]!.size
  let mut count := 0
  for r in [:rows] do
    for c in [:cols] do
      if !(isTree grid r c) then
        continue
      let maxD := min (rows - 1 - r) (cols - 1 - c)
      for d in [1:maxD + 1] do
        if isTree grid r (c + d) && isTree grid (r + d) c && isTree grid (r + d) (c + d) then
          count := count + 1
  return count

#guard countSquares (parseGrid exampleOne) == 1
#guard countSquares (parseGrid exampleTwo) == 2
#guard countSquares (parseGrid exampleFive) == 5
#guard countSquares (parseGrid exampleThirty) == 30

/-- Part 1 entry point called by `lake exe aoc 3`. -/
def solvePart1 (input : String) : Option Nat :=
  some (countSquares (parseGrid input))

def exampleRotatedOne : String :=
".#...
....#
.....
#....
...#."

def exampleRotatedFive : String :=
"#.###
.##.#
##.##
.#.#.
.##.#"

def exampleRotatedSix : String :=
"#..#..#
.......
.......
#..#..#
.......
.......
#..#..#"

def exampleSevenBySeven : String :=
"#######
#######
#######
#######
#######
#######
#######"

/-- Part 2 helper: Collect the `(r, c)` coordinates of every tree (`#`) in `grid`.
    Hint: Start with `let mut trees : Array (Nat × Nat) := #[]` and use `trees := trees.push (r, c)`. -/
def collectTrees (grid : Array (Array Char)) : Array (Nat × Nat) := Id.run do
  let mut trees : Array (Nat × Nat) := #[]
  for r in [:grid.size] do
    for c in [:grid[r]!.size] do
      if isTree grid r c then
        trees := trees.push (r, c)
  return trees

/-- Part 2: Count ALL squares (grid-aligned AND rotated!).
    Key geometry insight (no trigonometry or `Int` needed!):
    Every square has a unique top-most (or top-left) corner `P0 = (r, c)` and a
    next clockwise corner `P1 = (r1, c1)` with `r1 >= r` and `c1 > c`.
    Let `dr := r1 - r` and `dc := c1 - c`.
    Rotating `(dr, dc)` by 90° clockwise gives `(dc, -dr)`, so the other two corners are:
      - `P3 = (r + dc,      c - dr)`
      - `P2 = (r + dr + dc, c + dc - dr)`
    Check `c >= dr` (so `c - dr` doesn't underflow `Nat`!), then check
    `isTree grid (r + dc) (c - dr) && isTree grid (r + dr + dc) (c + dc - dr)`. -/
def countAllSquares (grid : Array (Array Char)) : Nat := Id.run do
  let trees := collectTrees grid
  let mut count := 0
  for (r, c) in trees do
    for (r1, c1) in trees do
      if r1 >= r && c1 > c then
        let dr := r1 - r
        let dc := c1 - c
        if c >= dr && isTree grid (r + dc) (c - dr) && isTree grid (r + dr + dc) (c + dc - dr) then
          count := count + 1
  return count

#guard countAllSquares (parseGrid exampleOne) == 1
#guard countAllSquares (parseGrid exampleRotatedOne) == 1
#guard countAllSquares (parseGrid exampleRotatedFive) == 5
#guard countAllSquares (parseGrid exampleRotatedSix) == 6
#guard countAllSquares (parseGrid exampleSevenBySeven) == 196

/-- Part 2 entry point called by `lake exe aoc 3`. -/
def solvePart2 (input : String) : Option Nat :=
  some (countAllSquares (parseGrid input))

end Day03
