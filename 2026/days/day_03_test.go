package days

import (
	"strings"
	"testing"
)

func TestDay03Part1(t *testing.T) {
	cases := []struct {
		grid string
		want int
	}{
		{"#...# ..... ..... ..... #...#", 1},
		{".#..# ..... ..... .#..# .....", 1},
		{"..... ..... .##.. .##.. .....", 1},
		{"#.### .##.# ##.## .#.#. .##.#", 1},
		{"#..# .##. .##. #..#", 2},
		{"#...# ..... ..#.# ..... #.#.#", 2},
		{"#...#.. ....... ..#...# ....... #...#.. ....... ..#...#", 2},
		{".##.. .##.# ..... #.##. ..##.", 2},
		{"#.#.# ..... #.#.# ..... #.#.#", 5},
		{"##### ##### ##### ##### #####", 30},
	}
	for _, c := range cases {
		got, _, err := day03(strings.ReplaceAll(c.grid, " ", "\n"))
		if err != nil {
			t.Fatal(err)
		}
		if got != c.want {
			t.Errorf("%s: got %v, want %d", c.grid, got, c.want)
		}
	}
}
