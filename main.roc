app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import cli.Stdout
import cli.Stderr
import cli.File
import cli.Path
import cli.Env
import cli.OsStr
import Solutions/Day01 as Day01
import Solutions/Day02 as Day02
import Solutions/Day03 as Day03
import Solutions/Day04 as Day04
import Solutions/Day05 as Day05
import Solutions/Day06 as Day06
import Solutions/Day07 as Day07
import Solutions/Day08 as Day08

main! = |args| {
	match run!(args) {
		Ok((part1, part2)) => {
			Stdout.line!("Part 1: ${part1.to_str()}")?
			Stdout.line!("Part 2: ${part2.to_str()}")?
			Ok({})
		}
		Err(InputNotFound) => {
			Stderr.line!("Unable to find puzzle input for selected day. Are you sure it's downloaded?")?
			Err(Exit(1))
		}
		Err(InvalidDay) => {
			Stderr.line!("Invalid day provided. Days must be integers between 1 and 12.")?
			Err(Exit(1))
		}
		Err(NoSolutionFound) => {
			Stderr.line!("Unable to find a solution for the selected day.")?
			Err(Exit(1))
		}
		Err(InvalidArgument) => {
			name = Env.program_name!()?
			Stdout.line!("Usage: ${name.display()} <day>")?
			Ok({})
		}
	}
}

run! = |args| {
	match args {
		[x] => {
			day = parse_day(x)?

			(part1, part2) = solution_for_day(day)?
			input = input_for_day!(day)?

			Ok((part1(input), part2(input)))
		}
		_ => Err(InvalidArgument)
	}
}

parse_day : OsStr -> Try(U64, [InvalidDay])
parse_day = |x| {
	day_str = x.to_str_try() ? |_| InvalidDay
	day = U64.from_str(day_str) ? |_| InvalidDay

	match day {
		d if d >= 1 and d <= 12 => Ok(d)
		_ => Err(InvalidDay)
	}
}

input_for_day! : U64 => _
input_for_day! = |day| match Path.read_utf8!("./inputs/${pad_left(day.to_str(), 2, "0")}.txt") {
	Ok(input) => Ok(input)
	Err(_) => Err(InputNotFound)
}

pad_left : Str, U64, Str -> Str
pad_left = |s, width, pad_char| {
	len = s.count_utf8_bytes()
	if len >= width {
		s
	} else {
		"${pad_char.repeat(width - len)}${s}"
	}
}

Solution(a) : (Answer(a), Answer(a))

Answer(a) : Str -> a

solution_for_day : U64 -> Try(Solution, [NoSolutionFound])
solution_for_day = |day| {
	match day {
		1 => Ok((Day01.part1, Day01.part2))
		2 => Ok((Day02.part1, Day02.part2))
		3 => Ok((Day03.part1, Day03.part2))
		4 => Ok((Day04.part1, Day04.part2))
		5 => Ok((Day05.part1, Day05.part2))
		6 => Ok((Day06.part1, Day06.part2))
		7 => Ok((Day07.part1, Day07.part2))
		8 => Ok((Day08.part1, Day08.part2))
		_ => Err(NoSolutionFound)
	}
}
