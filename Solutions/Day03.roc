Day03 :: {}.{
	Coord : { row : I64, col : I64 }

	parse_coords : Str -> List(Coord)
	parse_coords = |input|
		input.split_on("\n").map_with_index(
			|line, row| line.to_utf8().map_with_index(
				|c, col| {
					if c == '#' {
						Ok({ row: row.to_i64_wrap(), col: col.to_i64_wrap() })
					} else {
						Err(ItemWasGround)
					}
				},
			),
		).join().keep_oks(|v| v)

	solve : Str, (I64, I64 -> Bool) -> U64
	solve = |input, accept_edge| {
		coords = parse_coords(input)
		present = Set.from_list(coords)

		coords.map(
			|p1| coords.count_if(
				|p2| {
					if (p1 == p2) return False

					dr = p2.row - p1.row
					dc = p2.col - p1.col

					if (dr < 0 or dc <= 0 or !accept_edge(dr, dc)) return False

					p3 = { row: p2.row - dc, col: p2.col + dr }
					p4 = { row: p1.row - dc, col: p1.col + dr }

					present.contains(p3) and present.contains(p4)
				},
			),
		).sum()
	}

	part1 : Str -> U64
	part1 = |input| solve(input, |dr, _dc| dr == 0)

	part2 : Str -> U64
	part2 = |input| solve(input, |_, _| True)
}
