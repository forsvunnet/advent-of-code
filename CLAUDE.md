# Advent of Code

This repository holds solutions to the puzzles from https://adventofcode.com/.

## Layout

Each year has its own folder, for example `2025/`.

| Year | Language |
|------|----------|
| 2025 | Clojure  |
| 2026 | Go       |

Before you work on a day, read `AGENTS.md` in the folder of that year, if the folder has one.

The root of the repository holds only what is shared by all years:

- `CLAUDE.md`, the instructions for Claude.
- `.claude/`, the Claude settings and the project skills.

Keep year-specific tooling inside the folder of that year.

## Inputs

Each day has a puzzle input and a test input from the puzzle text.

- The puzzle input is `day_NN_input.txt`.
- The test input is `day_NN_test.txt`.

Do not commit the input files. The puzzle author asks people not to share them. `.gitignore` ignores all `*.txt` files.

## Puzzles and answers

Use the built-in browser for adventofcode.com. The user is signed in there.

- Read the puzzle text at `https://adventofcode.com/2026/day/N`.
- Copy the puzzle input from `https://adventofcode.com/2026/day/N/input`. Compare the SHA-256 hash of the saved file with the hash of the page text.
- Submit each answer in the answer field on the puzzle page. Do not ask the user first.
- Submit an answer only after the examples from the puzzle text pass.
- Read the result on the page. Commit the part only when the site says the answer is right.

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

The web page at http://aoc2026.test/answers shows all answers. The web needs Postgres.

The web is always on. A launchd agent, `~/Library/LaunchAgents/com.eivin.aoc2026.plist`, runs `laravel dev` at login and starts it again when it stops. `laravel dev` rebuilds the server when a Go file changes. A Herd proxy sends `aoc2026.test` to port 8000. Do not start `laravel dev` by hand, because port 8000 is in use.

- Read the output: `2026/storage/logs/dev.log`.
- Restart: `launchctl kickstart -k gui/$(id -u)/com.eivin.aoc2026`.
- Stop until the next login: `launchctl bootout gui/$(id -u)/com.eivin.aoc2026`.

Use the standard library and `go.laravel.com` only, unless the user asks for a dependency.

## 2025 (Clojure)

The 2025 solutions are finished. Change them only when the user asks.

## Commits

Commit and push after each meaningful code change. Each solved part is one such change. Use short messages, for example `day 6 part 2`.
