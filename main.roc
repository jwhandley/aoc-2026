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
import Solutions/Day09 as Day09

main! = |args| run!(args)

run! = |args| {
	match args {
		["all"] => {
			for day in 1..=12 {
				match solution_for_day(day) {
					Ok((part1, part2)) => {
						input = input_for_day!(day)?

						Stdout.line!("Solving day ${day.to_str()}")?
						Stdout.line!("Part 1: ${part1(input).to_str()}")?
						Stdout.line!("Part 2: ${part2(input).to_str()}")?
						Stdout.line!(List.repeat('-', 20) |> Str.from_utf8_lossy)?
					}
					_ => {
						return Ok({})
					}
				}
			}
			Ok({})
		}
		[x] => {
			day = parse_day(x)?
			(part1, part2) = solution_for_day(day)?

			input = input_for_day!(day)?

			Stdout.line!("Part 1: ${part1(input).to_str()}")?
			Stdout.line!("Part 2: ${part2(input).to_str()}")?

			Ok({})
		}
		_ => {
			name = Env.program_name!()?
			Stdout.line!("Usage: ${name.display()} <day>")?

			Ok({})
		}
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
		1 => Ok((|x| Day01.part1(x).to_str(), |x| Day01.part2(x).to_str()))
		2 => Ok((|x| Day02.part1(x).to_str(), |x| Day02.part2(x).to_str()))
		3 => Ok((|x| Day03.part1(x).to_str(), |x| Day03.part2(x).to_str()))
		4 => Ok((|x| Day04.part1(x).to_str(), |x| Day04.part2(x).to_str()))
		5 => Ok((|x| Day05.part1(x).to_str(), |x| Day05.part2(x).to_str()))
		6 => Ok((|x| Day06.part1(x).to_str(), |x| Day06.part2(x).to_str()))
		7 => Ok((|x| Day07.part1(x).to_str(), |x| Day07.part2(x).to_str()))
		8 => Ok((|x| Day08.part1(x).to_str(), |x| Day08.part2(x).to_str()))
		9 => Ok((|x| Day09.part1(x).to_str(), |x| Day09.part2(x).to_str()))
		_ => Err(NoSolutionFound)
	}
}
