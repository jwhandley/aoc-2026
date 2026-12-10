Day09 :: {}.{
	part1 = |input| {
		grid = parse_grid(input) |> fill_in

		score(grid)
	}

	part2 = |input| {
		grid = parse_grid(input) |> fill_in

		full = search2(grid)
		dbg full

		dbg print_grid(full ?? Dict.empty())

		score(full ?? Dict.empty())
	}

	Grid : Dict((I64, I64), Cell)
	Cell : [Obstructed, Vertical, Horizontal, UpRight, UpLeft, DownRight, DownLeft, Unknown]

	parse_grid : Str -> Grid
	parse_grid = |input| input.split_on("\n").map_with_index(
		|line, r| {
			line.to_utf8().map_with_index(
				|v, c| match v {
					'|' => ((r.to_i64_wrap(), c.to_i64_wrap()), Vertical)
					'-' => ((r.to_i64_wrap(), c.to_i64_wrap()), Horizontal)
					'F' => ((r.to_i64_wrap(), c.to_i64_wrap()), UpRight)
					'7' => ((r.to_i64_wrap(), c.to_i64_wrap()), UpLeft)
					'L' => ((r.to_i64_wrap(), c.to_i64_wrap()), DownRight)
					'J' => ((r.to_i64_wrap(), c.to_i64_wrap()), DownLeft)
					'#' => ((r.to_i64_wrap(), c.to_i64_wrap()), Obstructed)
					'.' => ((r.to_i64_wrap(), c.to_i64_wrap()), Unknown)
					_ => crash "Malformed input"
				},
			)
		},
	).join()
		|> Dict.from_list

	print_grid : Grid -> Str
	print_grid = |grid| {
		rows = grid.keys().map(|(r, _c)| r).max() ?? 0 + 1
		cols = grid.keys().map(|(_r, c)| c).max() ?? 0 + 1

		var $result = ['\n']

		for row in 0..=rows {
			for col in 0..=cols {
				v = grid.get((row, col)) ?? Obstructed

				c = match v {
					Vertical => '|'
					Horizontal => '-'
					UpRight => 'F'
					UpLeft => '7'
					DownRight => 'L'
					DownLeft => 'J'
					Unknown => '.'
					Obstructed => '#'
				}

				$result = $result.append(c)
			}

			$result = $result.append('\n')
		}

		Str.from_utf8_lossy($result)
	}

	score : Grid -> I64
	score = |grid| grid.fold(
		0,
		|acc, (r, c), v| match v {
			Vertical => acc + 2 * (r + 1 + 1000 * c)
			Horizontal => acc + 3 * (r + 1 + 1000 * c)
			UpRight => acc + 5 * (r + 1 + 1000 * c)
			UpLeft => acc + 7 * (r + 1 + 1000 * c)
			DownRight => acc + 11 * (r + 1 + 1000 * c)
			DownLeft => acc + 13 * (r + 1 + 1000 * c)
			_ => acc
		},
	)

	fill_in : Grid -> Grid
	fill_in = |grid| {
		match step(grid) {
			(True, next) => fill_in(next)
			(False, _) => grid
		}
	}

	is_single_loop : Grid -> Bool
	is_single_loop = |grid| {
		cells = grid.keep_if(|(_, v)| v != Obstructed).keys()
		match cells {
			[] => False
			[start, ..] => flood(grid, [start], Set.single(start)).len() == cells.len()
		}
	}

	flood : Grid, List((I64, I64)), Set((I64, I64)) -> Set((I64, I64))
	flood = |grid, frontier, seen| match frontier {
		[] => seen
		[pos, .. as rest] =>
			match grid.get(pos) {
				Ok(v) => {
					fresh = move(pos, v).keep_if(|p| !seen.contains(p))
					flood(grid, rest.concat(fresh), fresh.fold(seen, |s, p| s.insert(p)))
				}
				Err(_) => flood(grid, rest, seen)
			}
	}

	move : (I64, I64), Cell -> List((I64, I64))
	move = |(r, c), cell| match cell {
		Horizontal => [(r, c + 1), (r, c - 1)]
		Vertical => [(r - 1, c), (r + 1, c)]
		UpRight => [(r - 1, c), (r, c + 1)]
		UpLeft => [(r - 1, c), (r, c - 1)]
		DownRight => [(r + 1, c), (r, c + 1)]
		DownLeft => [(r + 1, c), (r, c - 1)]
		_ => []
	}

	search : Grid, List(((I64, I64))) -> Try(Grid, _)
	search = |grid, q| {
		dbg print_grid(grid)
		dbg q.first()
		match q {
			[] => if is_single_loop(grid) {
				Ok(grid)
			} else {
				Err(NotSingleLoop)
			}
			[(r, c), .. as rest] if grid.get((r, c)) == Ok(Unknown) => {
				neighbors = get_neighbors(grid, (r, c))
				options = possible(neighbors)

				options.fold_until(
					Err(Contradiction),
					|_, next|
						match search(update(grid, (r, c), next), rest) {
							Ok(solved) => Break(Ok(solved)) # found a solution, stop
							Err(_) => Continue(Err(Contradiction)) # dead end, try next option
						},
				)
			}
			[_, .. as rest] => search(grid, rest)
		}
	}

	search2 : Grid -> Try(Grid, _)
	search2 = |grid| {
		dbg print_grid(grid)
		match grid.keep_if(|(_, v)| v == Unknown).keys().first() {
			Ok((r, c)) => {
				neighbors = get_neighbors(grid, (r, c))
				options = possible(neighbors)

				options.fold_until(
					Err(Contradiction),
					|_, next|
						match search2(update(grid, (r, c), next)) {
							Ok(solved) => Break(Ok(solved)) # found a solution, stop
							Err(_) => Continue(Err(Contradiction)) # dead end, try next option
						},
				)
			}
			Err(_) => if is_single_loop(grid) {
				Ok(grid)
			} else {
				Err(NotSingleLoop)
			}
		}
	}

	Neighbors : { up : Edge, down : Edge, left : Edge, right : Edge }
	Edge : [Must, May, Cannot]

	possible = |{ up, down, left, right }| {
		horizontal = left != Cannot and right != Cannot and up != Must and down != Must
		vertical = up != Cannot and down != Cannot and left != Must and right != Must
		up_right = up != Must and right != Cannot and left != Must and down != Cannot
		down_right = down != Must and right != Cannot and left != Must and up != Cannot
		up_left = up != Must and left != Cannot and right != Must and down != Cannot
		down_left = down != Must and left != Cannot and right != Must and up != Cannot

		var $options = []

		if horizontal {
			$options = $options.append(Horizontal)
		}
		if vertical {
			$options = $options.append(Vertical)
		}
		if up_right {
			$options = $options.append(UpRight)
		}
		if down_right {
			$options = $options.append(DownRight)
		}
		if up_left {
			$options = $options.append(UpLeft)
		}
		if down_left {
			$options = $options.append(DownLeft)
		}

		$options
	}

	get_neighbors : Grid, (I64, I64) -> { up : Edge, down : Edge, left : Edge, right : Edge }
	get_neighbors = |grid, (r, c)| {
		up = grid.get((r - 1, c)) ?? Obstructed
		down = grid.get((r + 1, c)) ?? Obstructed
		left = grid.get((r, c - 1)) ?? Obstructed
		right = grid.get((r, c + 1)) ?? Obstructed

		up_edge = match up {
			Unknown => May
			Vertical | UpRight | UpLeft => Must
			Horizontal | DownRight | DownLeft | Obstructed => Cannot
		}

		down_edge = match down {
			Unknown => May
			Horizontal | UpRight | UpLeft | Obstructed => Cannot
			Vertical | DownRight | DownLeft => Must
		}

		left_edge = match left {
			Unknown => May
			Vertical | UpLeft | DownLeft | Obstructed => Cannot
			Horizontal | UpRight | DownRight => Must
		}

		right_edge = match right {
			Unknown => May
			Vertical | UpRight | DownRight | Obstructed => Cannot
			Horizontal | UpLeft | DownLeft => Must
		}

		{ up: up_edge, down: down_edge, left: left_edge, right: right_edge }
	}

	step : Grid -> (Bool, Grid)
	step = |grid| grid.fold(
		(False, grid),
		|acc, (r, c), v| if v != Unknown {
			acc
		} else {
			{ up, down, left, right } = get_neighbors(acc.1, (r, c))

			next = match (up, down, left, right) {
				(_, Must, _, Must) => UpRight
				(Cannot, _, Cannot, _) => UpRight
				(_, Must, Must, _) => UpLeft
				(Cannot, _, _, Cannot) => UpLeft
				(_, _, Must, Must) => Horizontal
				(Cannot, Cannot, _, _) => Horizontal
				(Must, Must, _, _) => Vertical
				(_, _, Cannot, Cannot) => Vertical
				(Must, _, _, Must) => DownRight
				(_, Cannot, Cannot, _) => DownRight
				(Must, _, Must, _) => DownLeft
				(_, Cannot, _, Cannot) => DownLeft
				_ => v
			}

			if next == v {
				acc
			} else {
				(True, update(acc.1, (r, c), next))
			}
		},
	)

	update : Grid, (I64, I64), Cell -> Grid
	update = |grid, (r, c), v| grid.update((r, c), |_| Ok(v))

	tiny_sample =
		\\F-7
		\\|#|
		\\L-J

	large_sample =
		\\..........
		\\.|.F..|...
		\\..|....-..
		\\...L.F-..J
		\\L...#...-.
		\\.....-...|
		\\..7#L..|..
		\\|.........
		\\..||..-.-.
		\\..........

	expect part1(tiny_sample) == 50104
	expect part2(empty_sample) == 662985
	expect part1(large_sample) == 1853455
	expect part2(large_sample) == 2663193

	empty_sample =
		\\...#..
		\\......
		\\F...F.
		\\L..7..
		\\......
		\\...#..

	full_sample =
		\\F-7#F7
		\\L.....
		\\F..JF.
		\\L..7..
		\\F.....
		\\L-J#LJ

	expect fill_in(parse_grid(empty_sample)) == parse_grid(full_sample)
}
