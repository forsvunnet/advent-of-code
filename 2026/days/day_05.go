package days

import (
	"fmt"
	"math"
	"strconv"
	"strings"
)

func init() { register(5, day05) }

type button func(int64) int64

func day05(input string) (any, any, error) {
	buttons, err := parseButtons(input)
	if err != nil {
		return nil, nil, err
	}
	return sum(reach(buttons, 3, math.MaxInt64)), sum(reach(buttons, math.MaxInt, 9999)), nil
}

func sum(reached map[int64]int) int64 {
	total := int64(0)
	for value := range reached {
		total += value
	}
	return total
}

// reach gives each value the screen can show after at most maxPresses presses,
// with the fewest presses that reach it. A press that would go past maxValue does nothing.
func reach(buttons []button, maxPresses int, maxValue int64) map[int64]int {
	reached := map[int64]int{0: 0}
	current := []int64{0}
	for presses := 1; presses <= maxPresses && len(current) > 0; presses++ {
		var next []int64
		for _, value := range current {
			for _, press := range buttons {
				result := press(value)
				if result > maxValue {
					continue
				}
				if _, seen := reached[result]; !seen {
					reached[result] = presses
					next = append(next, result)
				}
			}
		}
		current = next
	}
	return reached
}

func parseButtons(input string) ([]button, error) {
	var buttons []button
	for _, field := range strings.Fields(input) {
		label := strings.Trim(field, "[]")
		b, err := parseButton(label)
		if err != nil {
			return nil, fmt.Errorf("button %s: %w", field, err)
		}
		buttons = append(buttons, b)
	}
	return buttons, nil
}

func parseButton(label string) (button, error) {
	switch {
	case label == "oct":
		return func(v int64) int64 { return mustParse(strconv.FormatInt(v, 8)) }, nil
	case label == "bksp":
		return func(v int64) int64 { return v / 10 }, nil
	case strings.HasPrefix(label, "*"):
		a, err := strconv.ParseInt(label[1:], 10, 64)
		return func(v int64) int64 { return v * a }, err
	case strings.HasPrefix(label, "/"):
		a, err := strconv.ParseInt(label[1:], 10, 64)
		if err == nil && a == 0 {
			err = fmt.Errorf("divide by zero")
		}
		return func(v int64) int64 { return v / a }, err
	case strings.Contains(label, "->"):
		from, to, _ := strings.Cut(label, "->")
		return func(v int64) int64 {
			return mustParse(strings.ReplaceAll(strconv.FormatInt(v, 10), from, to))
		}, nil
	default:
		if _, err := strconv.ParseInt(label, 10, 64); err != nil {
			return nil, err
		}
		return func(v int64) int64 {
			if v == 0 {
				return mustParse(label)
			}
			return mustParse(strconv.FormatInt(v, 10) + label)
		}, nil
	}
}

// ponytail: int64 is enough for 3 presses. Move to math/big if the values grow past 18 digits.
func mustParse(digits string) int64 {
	v, err := strconv.ParseInt(digits, 10, 64)
	if err != nil {
		panic(err)
	}
	return v
}
