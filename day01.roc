app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import cli.Stdout
import cli.File
import cli.Path

main! = |_args| {
	input = Path.read_utf8!("./inputs/01.txt")?

	Stdout.line!("Part 1: ${part1(input).to_str()}")?
	Stdout.line!("Part 2: ${part2(input).to_str()}")?

	Ok({})
}

part1 : Str -> U64
part1 = |input| {
	nums : List(U64)
	nums = input.split_on("\n").keep_oks(|l| U64.from_str(l))

	counts : Dict(U64, U64)
	counts = nums.fold(
		Dict.empty(),
		|acc, next| acc.update(
			next,
			|v| match v {
				Ok(value) => Ok(value + 1)
				Err(Missing) => Ok(1)
			},
		),
	)

	result = counts
		.to_list()
		.sort_by_reversed(|(_, v)| v)
		.take_first(3)
		.map(|(k, _)| k)

	result.fold(1, U64.times)
}

part2 : Str -> U64
part2 = |input| {
	nums : List(U64)
	nums = input.split_on("\n").keep_oks(|l| U64.from_str(l))

	counts = nums.fold(
		Dict.empty(),
		|state, next| {
			total = (state.get(next) ?? 0.U64) + 1
			state.insert(next, total)
		},
	)
	result = counts
		.to_list()
		.sort_by(|(_, v)| v)
		.take_first(3)
		.map(|(k, _)| k)

	result.fold(1, U64.times)
}

sample =
	\\57
	\\57
	\\55
	\\57
	\\76
	\\78
	\\57
	\\45
	\\43
	\\78
	\\43
	\\76
	\\43
	\\78
	\\57
	\\45
	\\57
	\\76
	\\43
	\\43
	\\76

expect part1(sample) == 186276
expect part2(sample) == 193050
