package commands

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"strconv"

	laravel "go.laravel.com"
	"go.laravel.com/console"

	"app/days"
)

// MakeDay writes the start of a new day and its empty input files.
type MakeDay struct{}

func (*MakeDay) Name() string        { return "make:day" }
func (*MakeDay) Description() string { return "Create the files for a new day" }

func (*MakeDay) Arguments() []laravel.Argument {
	return []laravel.Argument{{Name: "DAY", Description: "The day number, 1 to 25", Required: true}}
}

const dayTemplate = `package days

func init() { register(%[1]d, day%02[1]d) }

func day%02[1]d(input string) (any, any, error) {
	return nil, nil, nil
}
`

func (*MakeDay) Run(ctx context.Context, c *console.Console) error {
	number, err := strconv.Atoi(c.Args[0])
	if err != nil || number < 1 || number > 25 {
		return fmt.Errorf("the day must be a number from 1 to 25, got %q", c.Args[0])
	}

	code := fmt.Sprintf("days/day_%02d.go", number)
	if err := create(code, fmt.Sprintf(dayTemplate, number)); err != nil {
		return err
	}
	c.Successf("Created %s", code)

	for _, test := range []bool{true, false} {
		path := days.InputPath(number, test)
		err := create(path, "")
		if errors.Is(err, fs.ErrExist) {
			continue
		}
		if err != nil {
			return err
		}
		c.Successf("Created %s", path)
	}
	return nil
}

// create writes a new file and fails if the file exists, so it never overwrites a solution or an input.
func create(path, content string) error {
	f, err := os.OpenFile(path, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return err
	}
	if _, err := f.WriteString(content); err != nil {
		f.Close()
		return err
	}
	return f.Close()
}
