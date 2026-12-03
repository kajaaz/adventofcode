import Std.Data.HashMap

/-!
# Advent of Code 2026 — Day 1: Dusty Shed
-/

namespace Day01

/-- Step 1: Parse the raw input string into a list of `Nat` IDs.
    Hint (from Lesson 1): `(input.splitOn "\n").filterMap (fun line => line.trimAscii.toNat?)` -/
def parseIds (input : String) : List Nat :=
  (input.splitOn "\n").filterMap (fun line => line.trimAscii.toNat?)

/-- Step 2: Count how many times each ID appears.
    Hint (from Lesson 2): Use `ids.foldl` with a `Std.HashMap Nat Nat`,
    `counts.getD id 0`, and `counts.insert id (count + 1)`. -/
def countFrequencies (ids : List Nat) : Std.HashMap Nat Nat :=
  ids.foldl (fun acc id => Std.HashMap.insert acc id (acc.getD id 0 + 1)) {}

/-- Step 3: Take the frequency map, find the 3 most common IDs, and multiply them.
    Hint (from Lesson 2):
    - `counts.toArray` gives `Array (Nat × Nat)` of `(id, freq)`
    - `.qsort (fun a b => a.2 > b.2)` sorts highest frequency first
    - `.toList.take 3` keeps the top 3 pairs
    - `.foldl (fun acc pair => acc * pair.1) 1` multiplies their IDs together -/
def topThreeProduct (counts : Std.HashMap Nat Nat) : Nat :=
  ((counts.toArray.qsort (fun a b => a.2 > b.2)).toList.take 3).foldl (fun acc pair => acc * pair.1) 1

def bottomThreeProduct (counts : Std.HashMap Nat Nat) : Nat :=
  ((counts.toArray.qsort (fun a b => a.2 < b.2)).toList.take 3).foldl (fun acc pair => acc * pair.1) 1

def solvePart1 (input : String) : Option Nat :=
  some (topThreeProduct (countFrequencies (parseIds input)))

def solvePart2 (input : String) : Option Nat :=
  some (bottomThreeProduct (countFrequencies (parseIds input)))

end Day01
