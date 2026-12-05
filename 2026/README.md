# Advent of Code 2026

The 2026 solutions, in Go. The app uses [Laravel for Go](https://laravel.com/go/docs). The Go module is named `app`.

## Layout

Each day is one file in `days/`.

```
days/
  days.go         # the list of days and the input paths
  day_01.go       # init adds day 1 to the list, day01 solves it
  day_02_test.go  # optional tests for day 2
inputs/
  day_01_input.txt
  day_01_test.txt
```

A solve function gets the whole input and returns both answers.

Git does not keep the files in `inputs/`. Put your own puzzle input in `day_NN_input.txt`. Put the example from the puzzle text in `day_NN_test.txt`.

## Add a day

Run this from the `2026/` folder:

```bash
go run . make:day 6
```

The command writes `days/day_06.go` and empty input files. It never overwrites a file.

## Run a day

Run this from the `2026/` folder:

```bash
go run . day:06
```

Add `--test` to use the test input:

```bash
go run . day:06 --test
```

A day command needs no database.

## Tests

```bash
go test ./...
```

## Web page

The page at `/answers` shows the answers of all days. The web needs Postgres. Copy `.env.example` to `.env` and set the database values.

Start the web with:

```bash
laravel dev
```

`laravel dev` builds the server again when a Go file changes.
