Day02 :: {}.{
	pattern : List(U8)
	pattern = "roygbv".to_utf8()

	part1 : Str -> U64
	part1 = |input| input.to_utf8().fold(0.U64, score)

	part2 : Str -> U64
	part2 = |input| solve(input.to_utf8(), 0)

	solve : List(U8), U64 -> U64
	solve = |candidates, current| {
		if (candidates.is_empty()) return current

		{ best, best_idx } = candidates.fold_with_index(
			{ best: 0, best_idx: 0 },
			|acc, item, idx| {
				next = score(current, item)
				if next > acc.best {
					{ best: next, best_idx: idx }
				} else {
					acc
				}
			},
		)

		solve(candidates.drop_at(best_idx), best)
	}

	score = |acc, next| {
		current_idx = acc % pattern.len()
		remaining = pattern
			.drop_first(current_idx + 1)
			.concat(pattern)
			.find_first_index(|x| x == next) ?? 0

		acc + remaining + 1
	}

	expect part1("obbvb") == 16
	expect part1("roygbv") == 11
	expect part1("vbgyor") == 30
	expect part1("vvvvvv") == 35

	expect part2("rybryb") == 32
	expect part2("vrvbvg") == 33
	expect part2("groovyyoyo") == 55
	expect part2("roygbvroygbvroygbv") == 103
}
