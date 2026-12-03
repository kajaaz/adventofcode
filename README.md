# adventofcode26

Advent of Code 2026 solutions and bite-sized Lean 4 learning exercises (15–20 min/day).

## Structure

- `2026/Learn/` : short Lean 4 lessons with `#guard` exercises (`Lesson00` → `Lesson03`)
- `2026/day1/`, `2026/day2/`, ... : daily solutions (`DayXX.lean`) and puzzle inputs (`input.txt`)
- `2026/Main.lean` : CLI runner

## Running

From inside `2026/`:

```bash
# Check a lesson
lake env lean Learn/Lesson00_Basics.lean

# Run a day's solution
lake exe aoc 1
```
