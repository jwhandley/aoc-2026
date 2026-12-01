app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import cli.Stdout
import cli.File
import cli.Path
import cli.Env
import Solutions/Day01 as Day01

main! = |args| {
	match args {
		[x] => {
			day = x.to_str_try()? |> U64.from_str()?
			input = input_for_day!(day)?

			(part1, part2) = solution_for_day(day)?

			Stdout.line!("Part 1: ${part1(input).to_str()}")?
			Stdout.line!("Part 2: ${part2(input).to_str()}")?
		}
		_ => {
			name = Env.program_name!()?
			Stdout.line!("Usage: ${name.display()} <day>")?
		}
	}
	Ok({})
}

input_for_day! : U64 => _
input_for_day! = |day| Path.read_utf8!("./inputs/${pad_left(day.to_str(), 2, "0")}.txt")

pad_left : Str, U64, Str -> Str
pad_left = |s, width, pad_char| {
	len = s.count_utf8_bytes()
	if len >= width {
		s
	} else {
		"${pad_char.repeat(width - len)}${s}"
	}
}

Solution : (Answer, Answer)

Answer : Str -> U64

solution_for_day : U64 -> Try(Solution, [NoSolutionFound])
solution_for_day = |day| {
	match day {
		1 => Ok((Day01.part1, Day01.part2))
		_ => Err(NoSolutionFound)
	}
}
