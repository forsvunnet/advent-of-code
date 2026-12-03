package answers

import (
	"errors"
	"fmt"
	"io/fs"

	"go.laravel.com/inertia"
	"go.laravel.com/web"

	"app/days"
)

type result struct {
	Part1 string `json:"part1"`
	Part2 string `json:"part2"`
	Error string `json:"error"`
}

type row struct {
	Day   int    `json:"day"`
	Test  result `json:"test"`
	Input result `json:"input"`
}

// Index solves every day on each request.
// ponytail: a slow day makes the page slow. Cache the answers if that happens.
func Index(r *web.Request) *web.Response {
	var rows []row
	for _, d := range days.All() {
		rows = append(rows, row{Day: d.Number, Test: solve(d, true), Input: solve(d, false)})
	}
	return inertia.Render("Answers/Index", inertia.Props{"rows": rows})
}

func solve(d days.Day, test bool) result {
	part1, part2, err := d.Run(test)
	if errors.Is(err, fs.ErrNotExist) {
		return result{Error: "no input file"}
	}
	if err != nil {
		return result{Error: err.Error()}
	}
	return result{Part1: fmt.Sprint(part1), Part2: fmt.Sprint(part2)}
}
