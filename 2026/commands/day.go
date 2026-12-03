package commands

import (
	"context"
	"flag"
	"fmt"

	laravel "go.laravel.com"
	"go.laravel.com/console"

	"app/days"
)

// Day runs one puzzle. Each day in the days package gets its own command, such as day:01.
type Day struct {
	day  days.Day
	test bool
}

func dayCommands() []laravel.Command {
	var commands []laravel.Command
	for _, d := range days.All() {
		commands = append(commands, &Day{day: d})
	}
	return commands
}

func (d *Day) Name() string        { return fmt.Sprintf("day:%02d", d.day.Number) }
func (d *Day) Description() string { return fmt.Sprintf("Solve day %d", d.day.Number) }

func (d *Day) Flags(flags *flag.FlagSet) {
	flags.BoolVar(&d.test, "test", false, "Use the test input")
}

func (d *Day) Run(ctx context.Context, c *console.Console) error {
	part1, part2, err := d.day.Run(d.test)
	if err != nil {
		return err
	}
	c.Linef("Part 1: %v", part1)
	c.Linef("Part 2: %v", part2)
	return nil
}
