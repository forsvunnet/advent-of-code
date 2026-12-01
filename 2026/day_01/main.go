package main

import (
	"fmt"
	"os"
	"slices"
	"strconv"
	"strings"
)

func main() {
	file := "day_01/day_01_input.txt"
	if len(os.Args) > 1 {
		file = os.Args[1]
	}
	data, err := os.ReadFile(file)
	if err != nil {
		panic(err)
	}

	counts := map[int]int{}
	for _, line := range strings.Fields(string(data)) {
		id, err := strconv.Atoi(line)
		if err != nil {
			panic(err)
		}
		counts[id]++
	}

	ids := make([]int, 0, len(counts))
	for id := range counts {
		ids = append(ids, id)
	}
	// ponytail: a tie for third place picks one ID at random order. The puzzle assumes no tie.
	slices.SortFunc(ids, func(a, b int) int { return counts[b] - counts[a] })

	fmt.Println("Part 1:", ids[0]*ids[1]*ids[2])
}
