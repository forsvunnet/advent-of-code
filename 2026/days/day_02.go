package days

import (
	"fmt"
	"strings"
)

func init() { register(2, day02) }

// The waypoint colours, in the order they repeat. The robot starts on red.
const colours = "roygbv"

func day02(input string) (any, any, error) {
	position, total := 0, 0
	for _, c := range strings.TrimSpace(input) {
		target := strings.IndexRune(colours, c)
		if target < 0 {
			return nil, nil, fmt.Errorf("unknown colour %q", c)
		}
		// The next waypoint of a colour is 1 to 6 steps ahead. The same colour is a full lap.
		distance := (target - position%6 + 6) % 6
		if distance == 0 {
			distance = 6
		}
		position += distance
		total += distance
	}
	return total, nil, nil
}
