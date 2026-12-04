Day04 :: {}.{
	part1 : Str -> U64
	part1 = |input| input.split_on("\n").map(solve).sum()

	part2 : Str -> U64
	part2 = |input| {
		barcode = input.to_utf8().keep_if(|c| c != '\n') |> Str.from_utf8_lossy
		solve(barcode)
	}

	solve = |barcode| {
		bytes = barcode.to_utf8()
		for n in 1..<bytes.len() {
			if (matches(bytes, n)) return n
		}

		bytes.len()
	}

	can_make : List(U8), List(U8) -> Bool
	can_make = |instructions, barcode| barcode.fold_with_index(
		True,
		|acc, b, i| acc and match (b, instructions.get_wrap(i)) {
			('?', _) => True
			(_, Ok('?')) => True
			(x, Ok(y)) => x == y
			_ => False
		},
	)

	matches : List(U8), U64 -> Bool
	matches = |barcode, n| {
		chunks = barcode.chunks_of(n)
		chunks.all(|c| c.len() < n or chunks.all(|v| can_make(c, v)))
	}

	expect part1("?rv") == 2
	expect part1("rgbrgbrgb") == 3
	expect part1("o??v???y") == 5
	expect part1("??bg?v??") == 4
	expect part1("??b?????") == 1
	expect part1("???") == 1
	expect part2("rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r") == 16
}
