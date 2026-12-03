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

Each day is one file in `days/`:

```
2026/
  days/
    days.go         # the list of days and the input paths
    day_01.go       # init adds day 1 to the list, day01 solves it
  inputs/
    day_01_input.txt
    day_01_test.txt
```

A solve function gets the whole input and returns both answers. Each day in the list gets a console command and a row on the web page.

Add a day from the `2026/` folder:

```bash
go run . make:day 2
```

`make:day` writes `days/day_02.go` and empty input files. It never overwrites a file.

Run a day from the `2026/` folder:

```bash
go run . day:01
```

Add `--test` to use the test input. A day command needs no database.

The web page at `/answers` shows all answers. Start it with `laravel dev`. The web needs Postgres.

Use the standard library and `go.laravel.com` only, unless the user asks for a dependency.

## 2025 (Clojure)

The 2025 solutions are finished. Change them only when the user asks.

## Commits

Commit each part as it is solved. Use short messages, for example `day 6 part 2`.
