// Package days holds the puzzle solutions. Each day file adds itself to the list in an init function.
package days

import (
	"fmt"
	"os"
	"slices"
)

// Day is one puzzle. Solve gets the whole input file and returns both answers.
type Day struct {
	Number int
	Solve  func(input string) (part1, part2 any, err error)
}

var all []Day

func register(number int, solve func(string) (any, any, error)) {
	all = append(all, Day{Number: number, Solve: solve})
}

// All returns the days in order.
func All() []Day {
	return slices.SortedFunc(slices.Values(all), func(a, b Day) int { return a.Number - b.Number })
}

// InputPath is relative to the 2026 folder.
func InputPath(number int, test bool) string {
	kind := "input"
	if test {
		kind = "test"
	}
	return fmt.Sprintf("inputs/day_%02d_%s.txt", number, kind)
}

// Run reads the input file of the day and solves it.
func (d Day) Run(test bool) (part1, part2 any, err error) {
	data, err := os.ReadFile(InputPath(d.Number, test))
	if err != nil {
		return nil, nil, err
	}
	return d.Solve(string(data))
}
