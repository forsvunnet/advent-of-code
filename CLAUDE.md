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

Go allows one `main` package for each folder. Thus each day gets its own folder:

```
2026/
  go.mod
  day_01/
    main.go
    day_01_input.txt
    day_01_test.txt
```

Use one `go.mod` in `2026/` for all days.

Run a day from the `2026/` folder:

```bash
go run ./day_01
```

Use the standard library only, unless the user asks for a dependency.

## 2025 (Clojure)

The 2025 solutions are finished. Change them only when the user asks.

## Commits

Commit each part as it is solved. Use short messages, for example `day 6 part 2`.
