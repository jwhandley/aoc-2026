Day08 :: {}.{
	part1 : Str -> U64
	part1 = |input| {
		config = parse_input(input)
		pw = solve(config)
		dbg pw

		0
	}

	part2 : Str -> U64
	part2 = |input| {
		config = parse_input(input)
		config2 = { ..config, start: config.start + 100_000_000_000_000 }

		pw = solve(config2)
		dbg pw

		0
	}

	sample_input =
		\\Seed: abcde
		\\Password start: 60
		\\Password length: 8

	expect solve(parse_input(sample_input)) == "dceacbed"

	Config : { seed : Str, start : U64, len : U64 }

	update_pw : List(U8), U64 -> List(U8)
	update_pw = |current, n| current.concat(current.sublist({ start: n, len: n + 1 }).rev())

	solve : Config -> Str
	solve = |config| {
		idxs : List(U64)
		idxs = (config.start..<config.start + config.len).iter().map(|i| idx_at(config, i - 1)).collect()

		idxs.keep_oks(|i| config.seed.to_utf8().get(i)) |> Str.from_utf8_lossy
	}

	triangle_root : U64 -> U64
	triangle_root = |x| (((8 * x + 1).to_dec().sqrt() - 1) / 2).to_u64_wrap()

	idx_at : Config, U64 -> U64
	idx_at = |config, n| if n < config.seed.count_utf8_bytes() {
		n
	} else {
		offset = n - config.seed.count_utf8_bytes()
		iteration = triangle_root(offset)
		from_end = offset - iteration * (iteration + 1) / 2
		source = 2 * iteration - from_end

		idx_at(config, source)
	}

	parse_input : Str -> Config
	parse_input = |input| input.split_on("\n").fold(
		{ seed: "", start: 0, len: 0 },
		|acc, next| match next {
			"Seed: ${seed}" => { ..acc, seed: seed }
			"Password start: ${start}" => { ..acc, start: U64.from_str(start) ?? 0 }
			"Password length: ${len}" => { ..acc, len: U64.from_str(len) ?? 0 }
			_ => acc
		},
	)
}
