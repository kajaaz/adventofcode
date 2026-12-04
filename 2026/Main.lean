import day1.Day01
import day2.Day02
import day3.Day03

private def formatAnswer (label : String) (ans : Option Nat) : String :=
  match ans with
  | some n => s!"{label}: {n}"
  | none   => s!"{label}: (not yet implemented)"

private def runDay (day : Nat) (inputPath : System.FilePath)
    (part1 : String → Option Nat) (part2 : String → Option Nat) : IO Unit := do
  if !(← inputPath.pathExists) then
    IO.eprintln s!"Input file not found: {inputPath}"
    return
  let input ← IO.FS.readFile inputPath
  IO.println s!"=== Advent of Code 2026 — Day {day} ==="
  IO.println (formatAnswer "Part 1" (part1 input))
  IO.println (formatAnswer "Part 2" (part2 input))

def main (args : List String) : IO Unit := do
  match args with
  | ["1"] => runDay 1 "day1/input.txt" Day01.solvePart1 Day01.solvePart2
  | ["2"] => runDay 2 "day2/input.txt" Day02.solvePart1 Day02.solvePart2
  | ["3"] => runDay 3 "day3/input.txt" Day03.solvePart1 Day03.solvePart2
  | []    =>
    IO.println "Usage: lake exe aoc <day>"
    IO.println "Example: lake exe aoc 1"
  | _     =>
    IO.eprintln s!"Unknown arguments: {args}. Try: lake exe aoc 1"
