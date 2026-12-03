# Advent of Code

This repository holds solutions to the puzzles from https://adventofcode.com/.

## Layout

Each year has its own folder, for example `2025/`.

| Year | Language |
|------|----------|
| 2025 | Clojure  |
| 2026 | Go       |

The root of the repository holds only what is shared by all years:

- `CLAUDE.md`, the instructions for Claude.
- `.claude/`, the Claude settings and the project skills.

Keep year-specific tooling inside the folder of that year.

## Inputs

Each day has a puzzle input and a test input from the puzzle text.

- The puzzle input is `day_NN_input.txt`.
- The test input is `day_NN_test.txt`.

Do not commit the input files. The puzzle author asks people not to share them. `.gitignore` ignores all `*.txt` files.

## 2026 (Go)

`2026/` is a Laravel for Go app (`go.laravel.com`, beta). `2026/AGENTS.md` describes the framework layout. The Go module is named `app`.

Each day is a console command:

```
2026/
  commands/
    commands.go     # registers each day in All
    day_01.go       # type Day01, command "day:01"
  inputs/
    day_01_input.txt
    day_01_test.txt
```

Add a day:

1. Write `commands/day_NN.go` with a `DayNN` type. Copy `day_01.go` as the pattern.
2. Add `&DayNN{}` to `All` in `commands/commands.go`.
3. Put the inputs in `inputs/`.

Run a day from the `2026/` folder:

```bash
go run . day:01
```

Add `--test` to use the test input. A day command needs no database.

Use the standard library and `go.laravel.com` only, unless the user asks for a dependency.

## 2025 (Clojure)

The 2025 solutions are finished. Change them only when the user asks.

## Commits

Commit each part as it is solved. Use short messages, for example `day 6 part 2`.
