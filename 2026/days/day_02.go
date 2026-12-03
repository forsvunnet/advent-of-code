package days

import (
	"fmt"
	"strings"
)

func init() { register(2, day02) }

// The waypoint colours, in the order they repeat. The robot starts on red.
const colours = "roygbv"

func day02(input string) (any, any, error) {
	var program []int
	for _, c := range strings.TrimSpace(input) {
		target := strings.IndexRune(colours, c)
		if target < 0 {
			return nil, nil, fmt.Errorf("unknown colour %q", c)
		}
		program = append(program, target)
	}
	return day02Part1(program), day02Part2(program), nil
}

func day02Part1(program []int) int {
	position, total := 0, 0
	for _, target := range program {
		// The next waypoint of a colour is 1 to 6 steps ahead. The same colour is a full lap.
		distance := (target - position%6 + 6) % 6
		if distance == 0 {
			distance = 6
		}
		position += distance
		total += distance
	}
	return total
}

// day02Part2 always takes the colour that is furthest ahead, from 6 steps down to 1.
func day02Part2(program []int) int {
	var left [6]int
	for _, target := range program {
		left[target]++
	}
	position, total := 0, 0
	for range program {
		for distance := 6; distance >= 1; distance-- {
			target := (position + distance) % 6
			if left[target] > 0 {
				left[target]--
				position = target
				total += distance
				break
			}
		}
	}
	return total
}
