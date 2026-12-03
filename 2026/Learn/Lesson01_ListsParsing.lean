/-!
# Lesson 1: Lists, `Option`, and Parsing Text (15–20 min)

Almost every Advent of Code puzzle starts the same way:
take a raw multi-line `String` and turn it into a `List` of numbers or structured values.

In this lesson you will learn:
- `List` literals and common operations (`map`, `filter`, `filterMap`, `foldl`)
- `Option` (`some x` / `none`) — Lean's safe alternative to `null`
- Splitting lines (`String.splitOn`) and parsing numbers (`String.toNat?`)
-/

namespace Learn.Lesson01

-- ============================================================================
-- 1. Lists
-- ============================================================================

def sampleNums : List Nat := [57, 57, 55, 76, 43]

#guard sampleNums.length == 5
#guard sampleNums.head? == some 57       -- safe! returns `Option Nat`
#guard ([] : List Nat).head? == none

-- `List.map` transforms every element:
#guard [1, 2, 3].map (fun x => x * 10) == [10, 20, 30]

-- `List.filter` keeps elements matching a predicate:
#guard [1, 2, 3, 4, 5].filter (fun x => x > 2) == [3, 4, 5]

-- `List.foldl` accumulates a list into a single value:
-- `foldl (fun acc elem => ...) initialAcc list`
#guard [2, 3, 4].foldl (fun acc x => acc + x) 0 == 9
#guard [2, 3, 4].foldl (fun acc x => acc * x) 1 == 24

-- ============================================================================
-- 2. `Option` and Parsing Strings into `Nat`
-- ============================================================================

-- Parsing a string might fail (for example, an empty trailing line `""`).
-- So `String.toNat?` returns `Option Nat`: either `some n` or `none`.
#guard "42".toNat? == some 42
#guard "not-a-number".toNat? == none
#guard "".toNat? == none

-- `String.trimAscii` removes leading/trailing ASCII whitespace (spaces, `\r`, `\n`).
-- It returns a `String.Slice` (a zero-copy view), which supports `.toString` and `.toNat?` directly!
#guard "  57 \r\n".trimAscii.toString == "57"
#guard "  57 \r\n".trimAscii.toNat? == some 57

-- `String.splitOn "\n"` splits a multi-line string into a `List String`.
def miniInput : String := "57\n76\n\n43\n"

#guard miniInput.splitOn "\n" == ["57", "76", "", "43", ""]

-- `List.filterMap` is `map` + drop all `none` values!
-- It is the cleanest way in Lean to parse lines while ignoring blank lines:
def parseNumbersExample (input : String) : List Nat :=
  (input.splitOn "\n").filterMap (fun line => line.trimAscii.toNat?)

#guard parseNumbersExample miniInput == [57, 76, 43]

-- ============================================================================
-- EXERCISES (10 min)
-- Replace `sorry` with your solution, then uncomment the `#guard` tests!
-- ============================================================================

/-- Exercise 1: Return the sum of all numbers in `xs` using `List.foldl`. -/
def sumList (xs : List Nat) : Nat :=
  xs.foldl (fun acc x => acc + x) 0

#guard sumList [] == 0
#guard sumList [10, 20, 30] == 60

/-- Exercise 2: Return the product of all numbers in `xs` using `List.foldl`.
    Hint: What should the initial accumulator be for multiplication? -/
def prodList (xs : List Nat) : Nat :=
  xs.foldl (fun acc x => acc * x) 1

#guard prodList [] == 1
#guard prodList [76, 57, 43] == 186276

/-- Exercise 3: Keep only numbers strictly greater than `threshold`, then double them. -/
def doubleAbove (threshold : Nat) (xs : List Nat) : List Nat :=
  (xs.filter (fun x => x > threshold)).map (fun x => x * 2)

#guard doubleAbove 5 [2, 5, 6, 10] == [12, 20]

/-- Exercise 4: Parse a comma-separated string of numbers like `"10, 20, 30"`
    into a `List Nat`, ignoring invalid/empty pieces.
    Hint: `splitOn ","`, `trimAscii`, `toNat?`, `filterMap`. -/
def parseCsvNats (s : String) : List Nat :=
  (s.splitOn ",").filterMap (fun x => x.trimAscii.toNat?)

#guard parseCsvNats "10, 20, , 30" == [10, 20, 30]

end Learn.Lesson01
