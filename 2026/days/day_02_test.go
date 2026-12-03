package days

import "testing"

func TestDay02(t *testing.T) {
	cases := []struct {
		program      string
		part1, part2 any
	}{
		{"obbvb", 16, nil},
		{"roygbv", 11, nil},
		{"vbgyor", 30, nil},
		{"vvvvvv", 35, nil},
		{"rybryb", nil, 32},
		{"vrvbvg", nil, 33},
		{"groovyyoyo", nil, 55},
		{"roygbvroygbvroygbv", nil, 103},
	}
	for _, c := range cases {
		part1, part2, err := day02(c.program)
		if err != nil {
			t.Fatal(err)
		}
		if c.part1 != nil && part1 != c.part1 {
			t.Errorf("%s part 1: got %v, want %v", c.program, part1, c.part1)
		}
		if c.part2 != nil && part2 != c.part2 {
			t.Errorf("%s part 2: got %v, want %v", c.program, part2, c.part2)
		}
	}
}
