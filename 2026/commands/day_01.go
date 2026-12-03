package commands

import (
	"context"
	"flag"
	"os"
	"slices"
	"strconv"
	"strings"

	"go.laravel.com/console"
)

// Day01 solves day 1 of Advent of Code 2026.
type Day01 struct {
	test bool
}

func (*Day01) Name() string        { return "day:01" }
func (*Day01) Description() string { return "Solve day 1" }

func (d *Day01) Flags(flags *flag.FlagSet) {
	flags.BoolVar(&d.test, "test", false, "Use the test input")
}

func (d *Day01) Run(ctx context.Context, c *console.Console) error {
	file := "inputs/day_01_input.txt"
	if d.test {
		file = "inputs/day_01_test.txt"
	}
	data, err := os.ReadFile(file)
	if err != nil {
		return err
	}

	counts := map[int]int{}
	for _, line := range strings.Fields(string(data)) {
		id, err := strconv.Atoi(line)
		if err != nil {
			return err
		}
		counts[id]++
	}

	ids := make([]int, 0, len(counts))
	for id := range counts {
		ids = append(ids, id)
	}
	// ponytail: a tie at the third place picks one ID in map order. The puzzle assumes no tie.
	slices.SortFunc(ids, func(a, b int) int { return counts[b] - counts[a] })

	n := len(ids)
	c.Linef("Part 1: %d", ids[0]*ids[1]*ids[2])
	c.Linef("Part 2: %d", ids[n-1]*ids[n-2]*ids[n-3])

	return nil
}
