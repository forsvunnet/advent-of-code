package days

import "strings"

func init() { register(3, day03) }

func day03(input string) (any, any, error) {
	grid := strings.Fields(input)
	tree := func(row, col int) bool { return row < len(grid) && grid[row][col] == '#' }

	// Each square has one top edge: two trees in a row. The side length tells where the bottom row is.
	squares := 0
	for row, line := range grid {
		for left := range line {
			if !tree(row, left) {
				continue
			}
			for right := left + 1; right < len(line); right++ {
				side := right - left
				if tree(row, right) && tree(row+side, left) && tree(row+side, right) {
					squares++
				}
			}
		}
	}
	return squares, nil, nil
}
