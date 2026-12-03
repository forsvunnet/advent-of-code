package commands

import laravel "go.laravel.com"

var All = append([]laravel.Command{
	&Inspire{},
	&MakeDay{},
}, dayCommands()...)
