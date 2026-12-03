package days

import "testing"

func TestDay02Part1(t *testing.T) {
	cases := map[string]int{
		"obbvb":  16,
		"roygbv": 11,
		"vbgyor": 30,
		"vvvvvv": 35,
	}
	for program, want := range cases {
		got, _, err := day02(program)
		if err != nil {
			t.Fatal(err)
		}
		if got != want {
			t.Errorf("%s: got %v, want %d", program, got, want)
		}
	}
}
