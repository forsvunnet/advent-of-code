package days

import "strings"

func init() { register(4, day04) }

func day04(input string) (any, any, error) {
	total := 0
	for _, barcode := range strings.Fields(input) {
		total += shortestLoop(barcode)
	}
	return total, nil, nil
}

// The shortest loop length where all known colors at the same place in the loop agree.
func shortestLoop(barcode string) int {
	for length := 1; length < len(barcode); length++ {
		if fits(barcode, length) {
			return length
		}
	}
	return len(barcode)
}

func fits(barcode string, length int) bool {
	loop := make([]byte, length)
	for i := range barcode {
		c := barcode[i]
		if c == '?' {
			continue
		}
		if loop[i%length] != 0 && loop[i%length] != c {
			return false
		}
		loop[i%length] = c
	}
	return true
}
