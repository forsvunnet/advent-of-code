package answers

import (
	"context"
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

// Index sends the day numbers at once. Each answer is a deferred prop in its own group,
// so the browser fetches the answers in parallel requests after the page renders.
func Index(r *web.Request) *web.Response {
	numbers := []int{}
	props := inertia.Props{}
	for _, d := range days.All() {
		numbers = append(numbers, d.Number)
		for _, test := range []bool{true, false} {
			key := propKey(d.Number, test)
			props[key] = inertia.Defer(func(context.Context) (result, error) { return solve(d, test), nil }, key)
		}
	}
	props["days"] = numbers
	return inertia.Render("Answers/Index", props)
}

// propKey is the prop name and the deferred group of one answer, for example day01Test.
func propKey(number int, test bool) string {
	kind := "Input"
	if test {
		kind = "Test"
	}
	return fmt.Sprintf("day%02d%s", number, kind)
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
