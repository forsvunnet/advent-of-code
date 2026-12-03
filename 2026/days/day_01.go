package days

import (
	"slices"
	"strconv"
	"strings"
)

func init() { register(1, day01) }

func day01(input string) (any, any, error) {
	counts := map[int]int{}
	for _, line := range strings.Fields(input) {
		id, err := strconv.Atoi(line)
		if err != nil {
			return nil, nil, err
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
	return ids[0] * ids[1] * ids[2], ids[n-1] * ids[n-2] * ids[n-3], nil
}
