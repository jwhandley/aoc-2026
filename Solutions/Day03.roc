Day03 :: {}.{
	Coord : { row : I64, col : I64 }

	parse_trees : Str -> List(Coord)
	parse_trees = |input|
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

	is_square : Set(Coord), Coord, Coord -> Try(Square, _)
	is_square = |coords, p1, p2| {
		dr = (p1.row - p2.row).abs()
		dc = (p1.col - p2.col).abs()

		r = p1.row.min(p2.row)
		c = p1.col.min(p2.col)
		top_left = { row: r, col: c }

		match (dr, dc) {
			(0, width) => {
				s = make_square(top_left, width)
				if has_square(coords, s) {
					Ok(s)
				} else {
					Err(NotASquare)
				}
			}
			(height, 0) => {
				s = make_square(top_left, height)

				if has_square(coords, s) {
					Ok(s)
				} else {
					Err(NotASquare)
				}
			}
			(_, _) => Err(NotASquare)
		}
	}

	Square : { top_left : Coord, top_right : Coord, bottom_left : Coord, bottom_right : Coord }

	make_square : Coord, I64 -> Square
	make_square = |top_left, size| {
		top_right = { row: top_left.row, col: top_left.col + size }
		bottom_left = { row: top_left.row + size, col: top_left.col }
		bottom_right = { row: top_left.row + size, col: top_left.col + size }
		{ top_left, top_right, bottom_left, bottom_right }
	}

	has_square : Set(Coord), Square -> Bool
	has_square = |coords, s| {
		coords.contains(s.top_left) and coords.contains(s.top_right) and coords.contains(s.bottom_left) and coords.contains(s.bottom_right)
	}

	combinations : List(a), U64 -> List(List(a))
	combinations = |items, k| match (items, k) {
		(_, 0) => [[]]
		([], _) => []
		([.. as xs, x], n) =>
			combinations(xs, n)
				.concat(combinations(xs, n - 1).map(|ys| ys.append(x)))
	}

	tuple_combinations : List(a) -> List((a, a))
	tuple_combinations = |items| combinations(items, 2).map_try(
		|pair| {
			x = pair.get(0)?
			y = pair.get(1)?

			Ok((x, y))
		},
	) ?? []

	part1 : Str -> U64
	part1 = |input| {
		trees = parse_trees(input)
		tree_set = Set.from_list(trees)

		tuple_combinations(trees).fold(
			Set.empty(),
			|acc, (p1, p2)| {
				match is_square(tree_set, p1, p2) {
					Ok(s) => acc.insert(s)
					_ => acc
				}
			},
		).len()
	}

	part2 : Str -> U64
	part2 = |input| {
		trees = parse_trees(input)
		tree_set = Set.from_list(trees)

		trees.fold(
			0,
			|acc, p1| trees.fold(
				acc,
				|total, p2| {
					if p1 == p2 {
						total
					} else {
						dr = p2.row - p1.row
						dc = p2.col - p1.col
						p3 = { row: p2.row - dc, col: p2.col + dr }
						p4 = { row: p1.row - dc, col: p1.col + dr }

						if tree_set.contains(p3) and tree_set.contains(p4) {
							total + 1
						} else {
							total
						}
					}
				},
			),
		) / 4
	}
}
