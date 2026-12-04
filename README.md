# Advent of Code 2026

My attempt at AOC 2026

## Daily loop

1. Put your input into `inputs/05.txt`, and each example from the puzzle into `examples` in
   `src/AoC.hs` as `(expected part 1, expected part 2, input)`, the input as a `"""` multiline string.
   Use `Nothing` for a part with no answer yet; only parts with an answer are run.
2. Run `watch 5` and edit `src/Day05.hs`. Each time you save, it reloads and prints:

   ```
   Day 05 - examples
     #1   part 1  OK    142
     #1   part 2  WRONG 0  expected 281
     1/2 passed

   Day 05 - input (inputs/05.txt)
     part 1  54632
     part 2  0
   ```

   Once the examples are all OK, the input answer is the one to submit.
