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

	part1 : Str -> U64
	part1 = |input| {
		trees = parse_trees(input)
		tree_set = Set.from_list(trees)

		trees.map(
			|p1| trees.count_if(
				|p2| {
					if (p1 == p2) return False
					if (p1.row > p2.row or p1.col >= p2.col) return False

					dr = p2.row - p1.row
					dc = p2.col - p1.col
					match (dr, dc) {
						(0, dx) => {
							p3 = { row: p2.row - dx, col: p2.col }
							p4 = { row: p1.row - dx, col: p1.col }

							tree_set.contains(p3) and tree_set.contains(p4)
						}
						(dy, 0) => {
							p3 = { row: p2.row, col: p2.col + dy }
							p4 = { row: p1.row, col: p1.col + dy }

							tree_set.contains(p3) and tree_set.contains(p4)
						}
						_ => False
					}
				},
			),
		).sum()
	}

	part2 : Str -> U64
	part2 = |input| {
		trees = parse_trees(input)
		tree_set = Set.from_list(trees)

		trees.map(
			|p1| trees.count_if(
				|p2| {
					if (p1 == p2) return False
					if (p1.row > p2.row or p1.col >= p2.col) return False

					dr = p2.row - p1.row
					dc = p2.col - p1.col
					p3 = { row: p2.row - dc, col: p2.col + dr }
					p4 = { row: p1.row - dc, col: p1.col + dr }

					tree_set.contains(p3) and tree_set.contains(p4)
				},
			),
		).sum()
	}
}
