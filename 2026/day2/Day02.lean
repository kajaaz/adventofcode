/-!
# Advent of Code 2026 — Day 2: Fulminating Farmland
-/

namespace Day02

/-- The six repeating waypoint colors in order. -/
inductive Color where
  | r | o | y | g | b | v
  deriving Repr, BEq

/-- Step 1: Parse a single character into `Option Color`.
    Hint: `match c with | 'r' => some .r | ... | _ => none` -/
def Color.ofChar? : Char → Option Color
  | 'r' => some Color.r
  | 'o' => some Color.o
  | 'y' => some Color.y
  | 'g' => some Color.g
  | 'b' => some Color.b
  | 'v' => some Color.v
  | _ => none

#guard Color.ofChar? 'r' == some .r
#guard Color.ofChar? 'v' == some .v
#guard Color.ofChar? '\n' == none

/-- Step 2: Map each color to its position `0..5` in the cycle `r o y g b v`. -/
def Color.index : Color → Nat
  | .r => 0
  | .o => 1
  | .y => 2
  | .g => 3
  | .b => 4
  | .v => 5

#guard Color.r.index == 0
#guard Color.v.index == 5

/-- Step 3: Distance from `cur` forward to the very next `target` waypoint (always `1..6`).
    Hint: Compare `cur.index` and `target.index`:
    - if `target.index > cur.index`, distance is `target.index - cur.index`
    - otherwise, wrap around the 6-color cycle: `6 + target.index - cur.index` -/
def stepDistance (cur target : Color) : Nat :=
   if target.index > cur.index then
     target.index - cur.index
   else
     6 + target.index - cur.index

#guard stepDistance .r .o == 1
#guard stepDistance .r .r == 6
#guard stepDistance .o .b == 3
#guard stepDistance .v .b == 5

/-- Step 4: Parse the program string into `List Color` using `String.toList` and `List.filterMap`. -/
def parseProgram (input : String) : List Color :=
  input.toList.filterMap Color.ofChar?

#guard (parseProgram "obbvb\n").length == 5

/-- Step 5: Starting at `.r`, sum the distances for every color in `program`.
    Hint: Use `Id.run do` with `let mut pos := Color.r` and `let mut total := 0`,
    OR `program.foldl (fun (pos, total) next => (next, total + stepDistance pos next)) (.r, 0)`. -/
def totalDistance (program : List Color) : Nat := Id.run do
  let mut cur := Color.r
  let mut total := 0
  for next in program do
    total := total + stepDistance cur next
    cur := next
  return total

#guard totalDistance (parseProgram "obbvb") == 16
#guard totalDistance (parseProgram "roygbv") == 11
#guard totalDistance (parseProgram "vbgyor") == 30
#guard totalDistance (parseProgram "vvvvvv") == 35


def solvePart1 (input : String) : Option Nat :=
  some (totalDistance (parseProgram input))

/-- Part 2: Rearrange `program` greedily so every move goes as far as possible.
    Key insight:
    - Staying on the same color gives distance `6` (the maximum possible!), so once
      you pick a color `c`, you immediately use ALL copies of `c`.
    - From `.r`, the colors in decreasing distance order are `[.r, .v, .b, .g, .y, .o]`. -/
def rearrangedDistance (program : List Color) : Nat := Id.run do
  let mut cur := Color.r
  let mut total := 0
  for c in [Color.r, .v, .b, .g, .y, .o] do
    let n := (program.filter (· == c)).length
    if n > 0 then
      total := total + stepDistance cur c + (n - 1) * 6
      cur := c
  return total

#guard rearrangedDistance (parseProgram "rybryb") == 32
#guard rearrangedDistance (parseProgram "vrvbvg") == 33
#guard rearrangedDistance (parseProgram "groovyyoyo") == 55
#guard rearrangedDistance (parseProgram "roygbvroygbvroygbv") == 103

/-- Part 2 entry point called by `lake exe aoc 2`. -/
def solvePart2 (input : String) : Option Nat :=
  some (rearrangedDistance (parseProgram input))

end Day02
