package days

import "strings"

func init() { register(3, day03) }

type point struct{ row, col int }

func day03(input string) (any, any, error) {
	grid := strings.Fields(input)
	tree := func(p point) bool {
		return p.row >= 0 && p.row < len(grid) && p.col >= 0 && p.col < len(grid[p.row]) && grid[p.row][p.col] == '#'
	}
	var trees []point
	for row, line := range grid {
		for col := range line {
			if tree(point{row, col}) {
				trees = append(trees, point{row, col})
			}
		}
	}
	return day03Part1(trees, tree), day03Part2(trees, tree), nil
}

// Each square has one top edge: two trees in a row. The side length tells where the bottom row is.
func day03Part1(trees []point, tree func(point) bool) int {
	squares := 0
	for _, a := range trees {
		for _, b := range trees {
			side := b.col - a.col
			if b.row == a.row && side > 0 && tree(point{a.row + side, a.col}) && tree(point{b.row + side, b.col}) {
				squares++
			}
		}
	}
	return squares
}

// Each pair of trees is one edge. Turning the edge 90 degrees gives the other two corners.
// Every square has 4 edges that point the same way round, so each square is counted 4 times.
// ponytail: O(trees²) pairs. That is about 1.8 million for the puzzle input, which is fast.
func day03Part2(trees []point, tree func(point) bool) int {
	count := 0
	for _, a := range trees {
		for _, b := range trees {
			if a == b {
				continue
			}
			dRow, dCol := b.row-a.row, b.col-a.col
			if tree(point{b.row + dCol, b.col - dRow}) && tree(point{a.row + dCol, a.col - dRow}) {
				count++
			}
		}
	}
	return count / 4
}
