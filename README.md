# Advent of Code

Isn't it the most wonderful and joyful time of the year?

## Haskell runner

See [the runner guide](runner/haskell/README.md) for Cabal commands, part filters,
parallel tests, timeouts, and the shared library for future years.

```sh
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --year 2024
```

# 2026

| Day | Language  | Solution | Reflection |
|-----|-----------|----------|------------|
| 1   | Haskell & Wyrm (mostly js bindings for the loops)  | [wyrm](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day01/wyrm/Day01.wyrm) [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day01/haskell/Solution.hs)        | -          |
| 2   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day02/haskell/Solution.hs)        | made some silly mistakes, but it all went well! I also wrote too much code for just a simple day.          |
| 3   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day03/haskell/Solution.hs)        | -          |
| 4   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day04/haskell/Solution.hs)        | -          |
| 5   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day05/haskell/Solution.hs)        | -          |
| 6   |  |         | -          |
| 7   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day07/haskell/Solution.hs)        | only part a          |
| 8   | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day08/haskell/Solution.hs)        | -          |
| 9   |  |         | -          |
| 10  |  |         | -          |
| 11  | Haskell | [haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2026/day11/haskell/Solution.hs)        | only part a          |

# 2025

| Day | Language  | Solution | Reflection |
|-----|-----------|----------|------------|
| 1   | L∃∀N      | [Click me](https://github.com/0xmycf/Advent-of-code/blob/main/2025/day01/Day01.lean) | I hate this kind of math. Dependent types don't save me from thinking wrong. |
| 2   | L∃∀N      | [Click me](https://github.com/0xmycf/Advent-of-code/blob/main/2025/day02/Day02.lean) |   This is gonna be a hard year... Sometimes proving some type, condition or termination seems almost impossible; Strings are the worst to work with for me so far... |
| 3   | L∃∀N      | [Click me](https://github.com/0xmycf/Advent-of-code/blob/main/2025/day03/Day03.lean) | Mutable State, Variables and For Loops. No Proofs or dependend types today. |
| 4   | L∃∀N      | [Click me](https://github.com/0xmycf/Advent-of-code/blob/main/2025/day04/Day04.lean | Because I need to proof subtypes all the time (which makes sense), I feel like its almost impossible (for me) to use the dependend types in lean. For example: I could model the return type of the neighbours functions very easily, but the proof that my function actually returns these Points is quite tediuos / hard, even though the conditions are easy enough. |
| 5   | L∃∀N      | None yet |            |
| 6   | L∃∀N      | None yet |            |
| 7   | L∃∀N      | None yet |            |
| 8   | L∃∀N      | None yet |            |
| 9   | L∃∀N      | None yet |            |
| 10  | L∃∀N      | None yet |            |
| 11  | L∃∀N      | None yet |            |
| 12  | L∃∀N      | None yet |            |

# 2024

Multi language year! 
(No [Forther](http://github.com/0xmycf/Forther) this year... I didn't get to a point where
I could use it for AOC yet.)

| Day | Language  | Solution | Reflection |
|-----|-----------|----------|------------|
| 1   | bash!     | [Bash](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day01/day01.sh)     | I dont like bash (but I learned a ton (which says a lot about my bash knowledge))          |
| 2   | fish!     | [fish](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day02/day02.fish)        | I like fish. But erasing a variable is written and not `set -e tmp` `set -e $tmp`. I should also re-read the assignment from time to time so i dont waste a lot of time trying to do the opposite of what the assignment is asking. |
| 3   | "R"!      | [R](https://github.com/0xmycf/Advent-of-code/blob/main/2024/day03/day03.r)        | I didn't learn much about R today. [Using DFA's to solve 2024 Day 3](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day03/readme.md) |
| 4   | TCL?!     | /        | /          |
| 5   | ~~Julia?!~~ [Roc](https://www.roc-lang.org/tutorial#pattern-matching)!   | [Roc](https://github.com/0xmycf/Advent-of-code/blob/main/2024/day05/main.roc)        | (Just part A for now) Roc is really nice, but the tooling needs some work. Syntax highlighting just does not seem to work properly. Ad Hoc Sum and Product types are exactly as nice as I imagined them! Why does Roc have `\x -> x` and `|x| x` though?             |
| 6   | Dart!     | [Dart](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day06/day06.dart)        | Dart was the most fun (outside of Haskell) I had so far. Pretty enjoyable langauge.          |
| 7   | ~~C?!~~ Haskell       | [Haskell](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day07/day07.hs)       | I couldnt bring myself to write this in C... |
| 8   | Gleam!    | [Gleam](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day08/src/day08.gleam)    | It took soo long to set everything up...  At this point I am not sure if I want to continue the polyglot run...     |
| 9   | ~~LISP?!~~ | [Haskell](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day09/day09.hs)        | I started using Clojure, but I don't think I can manage this problem in a immutable,  functional language i dont know. But I'll try. Clojure is lots of fun. This is also the first time I've been using Vectors et al in Haskell.          |
| 10  | Ruby!     | [Ruby 3](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day10/day10.rb)        | Pretty fun and straight forward. Solved part b before I solved part a |
| 11  | TS!       | [Typescript](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day11/day11.ts) and [Haskell](https://github.com/0xmycf/Advent-of-code/blob/2024/2024/day11/main.hs)        | Typescript annoyed me so much, that I re-wrote the whole thing in haskell and debugged it there. Both solutions are identical in its core |
| 12  | Scala?!   | /        | /          |
| 13  | Zig?!     | /        | /          |
| 14  | Ocaml?!   | /        | /          |
| 15  | Java!     | [Java](https://github.com/0xmycf/Advent-of-code/blob/main/2024/day15/aoc-day15/src/main/java/me/mycf/App.java)        | Same stuff as Dart, literally nothing fancy but boilerplate...          |
| 16  | Rust?!    | /        | /          |
| 17  | Python?!  | /        | /          |
| 18  | Go?!      | /        | /          |
| 19  | "Lua"!    | ['Lua'](https://github.com/0xmycf/Advent-of-code/blob/main/2024/day19/day19_v2.lua)        | NFA's?! Lua does not have proper regexes, so I kind of used something else to actually solve it... |
| 20  | C++?!     | /        | /          |
| 21  | C#?!      | /        | /          |
| 22  | PHP?!     | /        | /          |
| 23  | Lean?!    | /        | /          |
| 24  | Haskell!  | /        | /          |
| 25  | Haskell!  | /        | /          |

# 2023

I'll do it in a few different langauges this year, depending on my mood (or if I think I have to do some more studying on R/Java).

| Day | Language | Solution | Reflection |
|-----|----------|----------|------------|
| 1   | Haskell, R (only a) | [Haskell](./2023/haskell/aoc23/src/Days/Day1.hs), [incomplete and messy R](./2023/r/day1.r) | Not a day that favours functional programming |
| 2   | Haskell  | [Haskell](./2023/haskell/aoc23/src/Days/Day2.hs)        | Very nice. Used a semigroup instance and lots of datatypes :handsup: |
| 3   | Haskell  | [Haskell](./2023/haskell/aoc23/src/Days/Day3.hs)        | Very quick and dirty, did not bother too look over it again. The solutions was quite straight forward though. Compared to the previous day 3 problems this seems quite bloated.|
| 4   | Haskell  | [Haskell](./2023/haskell/aoc23/src/Days/Day4.hs)        | This is where Haskell's laziness shines. I was unable to get the tie ([tying the knot](https://wiki.haskell.org/Tying_the_Knot)) and got some inspiration of the internet. My basic idea was correct though and I was really close to the real solution |
| 5   | Gleam    | [Gleam (only a so far)](./2023/gleam/src/aoc23.gleam)        | Trying out gleam, `use` can be quite handy, but also quite confusing.          |
| 6   | idk yet  | /        | /          |
| 7   | idk yet  | /        | /          |
| 8   | idk yet  | /        | /          |
| 9   | idk yet  | /        | /          |
| 10  | idk yet  | /        | /          |
| 11  | idk yet  | /        | /          |
| 12  | idk yet  | /        | /          |
| 13  | idk yet  | /        | /          |
| 14  | idk yet  | /        | /          |
| 15  | idk yet  | /        | /          |
| 16  | idk yet  | /        | /          |
| 17  | idk yet  | /        | /          |
| 18  | idk yet  | /        | /          |
| 19  | idk yet  | /        | /          |
| 20  | idk yet  | /        | /          |
| 21  | idk yet  | /        | /          |
| 22  | idk yet  | /        | /          |
| 23  | idk yet  | /        | /          |
| 24  | idk yet  | /        | /          |
| 25  | idk yet  | /        | /          |

# 2022

## [Haskell](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22)

- [Day 1](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/DayOne.hs) | No Reflection
- [Day 2](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/DayTwo.hs) | [Reflection](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/reflection/day2.md)
- [Day 3](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day03.hs)  | No Reflection
- [Day 4](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day04.hs)  | No Reflection
- [Day 5](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day05.hs)  | No Reflection (But the parsing took too long lol) (also covid edition :(  )
- [Day 6](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day06.hs)  | No Reflection
- [Day 7](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day07.hs)  | No Reflection
- [Day 8](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day08.hs)  | For some reason I did not want to use brainpower on this one, so its not really nice.
- [Day 9](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day09.hs)  | This Day took me too long.. First my snake was too short and then I couldn't figure out where I would need the sgn function... A little bug chocked me almost to death today...
- [Day 10](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day10.hs)  | Tried to use lenses today, went well but the solution is really verbose. (Part B can only be run from ghci)
- [Day 11](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day11.hs)  | Huh, Part a was harder.
- [Day 12](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day12.hs)  | No Reflection
- [Day 13](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day13.hs)  | I think using `sort` was cheating but oh well.
- [Day 14](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day14.hs)  | This one was slow, but is fast now.
- [Day 15](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day15.hs)  | This one was slow and is still slow.
- Day 16 soon?
- Day 17 soon
- [Day 18](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day18.hs)  | Eh, its okay.
- [Day 19](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day19.hs)  | Slow, the GC uses the most time here too. [I watched this video and oriented myself on it (Because I am bad at optimizing things).](https://www.youtube.com/watch?v=5rb0vvJ7NCY&t). I might come back in the future and make it faster.
- Day 20 soon
- [Day 21](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day21.hs)  | Part B was trivial in Haskell (tying the knot), I used the guessing game strategy for part b, because I did not want to think about this too hard today.
- Day 22 soon
- Day 23 soon
- Day 25 soon
- [Day 25](https://github.com/0xmycf/Advent-of-code/blob/main/2022/aoc22/src/Days/Day25.hs)  | Hmpf, one of those days that took me longer than it should have.

## [BQN](https://github.com/0xmycf/Advent-of-code/blob/main/2022/bqn-22)

- [Day 1](https://github.com/0xmycf/Advent-of-code/blob/main/2022/bqn-22/day1.bqn) | Great start to learn BQN!

## [Lua](https://github.com/0xmycf/Advent-of-code/blob/main/2022/lua)

- [Day 1](https://github.com/0xmycf/Advent-of-code/blob/main/2022/lua/day1.lua) | Is this how you do lua?

Everything is CC-BY-SA-NC unless otherwise specified.
Any used library or package might have their own licence.
