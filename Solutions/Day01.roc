Day01 :: {}.{
	part1 : Str -> U64
	part1 = |input| {
		nums : List(U64)
		nums = input.split_on("\n").keep_oks(|l| U64.from_str(l))

		counts = histogram(nums)

		result = counts
			.to_list()
			.sort_by_reversed(|(_, v)| v)
			.take_first(3)
			.map(|(k, _)| k)

		result.fold(1, U64.times)
	}

	a.Hashable : where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]

	histogram : List(a) -> Dict(a, U64) where [a.Hashable]
	histogram = |items| items.fold(
		Dict.empty(),
		|acc, next| acc.update(
			next,
			|v| match v {
				Ok(value) => Ok(value + 1)
				Err(Missing) => Ok(1)
			},
		),
	)

	part2 : Str -> U64
	part2 = |input| {
		nums : List(U64)
		nums = input.split_on("\n").keep_oks(|l| U64.from_str(l))

		counts = histogram(nums)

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

}
