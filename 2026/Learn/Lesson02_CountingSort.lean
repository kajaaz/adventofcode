import Std.Data.HashMap

/-!
# Lesson 2: Counting with `Std.HashMap` & Sorting with `Array` (15–20 min)

This lesson gives you the exact tools needed to solve **Day 1 (Dusty Shed)**!

In this lesson you will learn:
- Pairs (`Prod`, written `(a, b)` with `.1` and `.2`)
- Counting frequencies with `Std.HashMap`
- Converting to `Array`, sorting with `Array.qsort`, and taking the top `k` items
-/

namespace Learn.Lesson02

-- ============================================================================
-- 1. Pairs (`a × b`)
-- ============================================================================

def idAndCount : Nat × Nat := (57, 6)
#guard idAndCount.1 == 57
#guard idAndCount.2 == 6

-- ============================================================================
-- 2. Counting with `Std.HashMap`
-- ============================================================================

-- `Std.HashMap K V` maps keys of type `K` to values of type `V`.
-- Note: Lean values are immutable by default, so `insert` returns an updated map
-- (and Lean's runtime mutates it in-place when unshared — fast AND pure!).

def demoMap : Std.HashMap Nat Nat :=
  let m : Std.HashMap Nat Nat := {}
  let m := m.insert 57 1
  let m := m.insert 76 2
  m

-- Look up with `getD key default` (returns `default` if key is missing):
#guard demoMap.getD 57 0 == 1
#guard demoMap.getD 99 0 == 0

-- You can update a count cleanly with `foldl`:
def countItems (xs : List Nat) : Std.HashMap Nat Nat :=
  xs.foldl (fun counts x =>
    let current := counts.getD x 0
    counts.insert x (current + 1)
  ) {}

#guard (countItems [57, 76, 57, 43, 57]).getD 57 0 == 3
#guard (countItems [57, 76, 57, 43, 57]).getD 76 0 == 1
#guard (countItems [57, 76, 57, 43, 57]).getD 10 0 == 0

-- ============================================================================
-- 3. Converting to `Array`, Sorting with `qsort`, and Taking Top `k`
-- ============================================================================

-- `HashMap.toArray` gives `Array (K × V)` of `(key, value)` pairs.
-- `Array.qsort (fun a b => ...)` sorts using a `<` comparator (true if `a` comes before `b`).
def sortedDesc : Array Nat :=
  #[3, 1, 4, 1, 5, 9].qsort (fun a b => a > b)

#guard sortedDesc == #[9, 5, 4, 3, 1, 1]

-- Convert back to `List` with `.toList` and take the first `k` items with `.take k`:
#guard sortedDesc.toList.take 3 == [9, 5, 4]

-- ============================================================================
-- EXERCISES (10 min)
-- Replace `sorry` with your solution, then uncomment the `#guard` tests!
-- ============================================================================

/-- Exercise 1: Return the number of distinct values in `xs`.
    Hint: Build a `Std.HashMap` with `countItems` and use `.size`. -/
def countDistinct (xs : List Nat) : Nat :=
  (countItems xs).size

#guard countDistinct [57, 57, 76, 43, 76] == 3
#guard countDistinct [] == 0

/-- Exercise 2: Sort a list of `(id, count)` pairs in **descending** order of `count`
    (highest count first).
    Hint: Convert `pairs` to an `Array` with `.toArray`, use `.qsort`, then `.toList`. -/
def sortByCountDesc (pairs : List (Nat × Nat)) : List (Nat × Nat) :=
  (pairs.toArray.qsort (fun a b => a.2 > b.2)).toList

#guard sortByCountDesc [(43, 5), (57, 6), (45, 2)] == [(57, 6), (43, 5), (45, 2)]

/-- Exercise 3: Return the `k` most frequent IDs from `xs` (highest count first).
    Hint: `countItems` → `.toArray` → `.qsort` by `.2` descending → `.toList` → `.take k` → `.map (·.1)`. -/
def topKIds (k : Nat) (xs : List Nat) : List Nat :=
  (((countItems xs).toArray.qsort (fun a b => a.2 > b.2)).toList.take k).map (·.1)

#guard topKIds 2 [10, 20, 10, 30, 20, 10] == [10, 20]

-- Once Exercise 3 passes, you have everything you need to solve `day1/Day01.lean`!

end Learn.Lesson02
