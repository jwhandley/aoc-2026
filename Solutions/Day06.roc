Day06 :: {}.{
	part1 : Str -> U64
	part1 = |input| {
		graph = parse_graph(input)

		degree = degrees(graph)
		corners = degree.keep_if(|(_k, v)| v == 2).keys()
		dists = corners.map(|n| search(graph, [(n, 0)], Dict.from_list([(n, 0)])))

		graph.keys().find_first(
			|node| dists
				.map_try(|c| c.get(node))
				.catch(|_| False, |v| all_equal(v)),
		) ?? 0
	}

	part2 : Str -> U64
	part2 = |input| {
		coords = get_coords(input) ?? Dict.empty()

		t1 = (47, 30)
		t2 = (29, 59)
		t3 = (56, 35)

		result = solve(coords, [t1, t2, t3], 2026) ?? (0, 0)

		(result.0 * 100 + result.1).to_u64_wrap()
	}

	get_coords = |input| {
		graph = parse_graph(input)

		size = sqrt(graph.len())

		degree = degrees(graph)
		corners = degree.keep_if(|(_k, v)| v == 2).keys()
		dists = corners.map(|n| (n, search(graph, [(n, 0)], Dict.from_list([(n, 0)])))) |> Dict.from_list

		top_left = corners.first()?
		bottom_right = corners.find_first(
			|c| {
				cost = dists.get(top_left) ?? Dict.empty()
				cost.get(c).catch(|_| False, |v| v == 2 * size - 2)
			},
		)?

		top_right = corners.find_first(|c| c != top_left and c != bottom_right)?

		coords = graph.keys().keep_oks(
			|node| {
				d_top_left = dists.get(top_left)?
				d_top_right = dists.get(top_right)?

				a = d_top_left.get(node)?.to_i128()
				b = d_top_right.get(node)?.to_i128()

				x = (a - b + size.to_i128() - 1) / 2
				y = (a + b - (size.to_i128() - 1)) / 2
				Ok((node, (x, y)))
			},
		)
			|> Dict.from_list

		Ok(coords)
	}

	solve : Dict(U64, Coord), List(Coord), U64 -> Try((I128, I128), _)
	solve = |coords, ts, target| {
		p1 = coords.get(1)?
		p2 = coords.get(2)?
		p3 = coords.get(3)?

		(m, t) = find_transform([p1, p2, p3], ts)?
		p = coords.get(target)?
		Ok(transform(p, m, t))
	}

	find_transform = |froms, tos| {
		p1 = froms.first()?
		pt = tos.first()?

		rotations.keep_oks(
			|m| {
				t = translation(m(p1), pt)

				ts = List.map2(
					froms,
					tos,
					|p, target| {
						translation(m(p), target)
					},
				)

				if (ts.all(|x| x == t)) Ok((m, t)) else Err(Invalid)
			},
		).first()
	}

	Coord : (I128, I128)
	Rotation : Coord -> Coord

	transform : Coord, Rotation, Coord -> Coord
	transform = |from, m, (dx, dy)| {
		(x, y) = m(from)
		(x + dx, y + dy)
	}

	rotations : List(Coord -> Coord)
	rotations = [|(x, y)| (x, y), |(x, y)| (-x, y), |(x, y)| (x, -y), |(x, y)| (-x, -y), |(x, y)| (y, x), |(x, y)| (-y, x), |(x, y)| (y, -x), |(x, y)| (-y, -x)]

	translation : Coord, Coord -> Coord
	translation = |(x1, y1), (x2, y2)| (x2 - x1, y2 - y1)

	all_equal = |xs| Set.from_list(xs).len() == 1

	sqrt : U64 -> U64
	sqrt = |x| {
		go = |guess| match guess * guess {
			n if n == x => guess
			_ => go((guess + x / guess) / 2)
		}

		go(x / 2)
	}

	Graph : Dict(U64, List(U64))

	degrees : Graph -> Dict(U64, U64)
	degrees = |graph| graph.map(|_, nbrs| nbrs.len())

	add_edge : Graph, U64, U64 -> Graph
	add_edge = |graph, i, j| graph.update(
		i,
		|nbrs| match nbrs {
			Ok(xs) if !xs.contains(j) => Ok(xs.append(j))
			Ok(xs) => Ok(xs)
			_ => Ok([j])
		},
	).update(
		j,
		|nbrs| match nbrs {
			Ok(xs) if !xs.contains(i) => Ok(xs.append(i))
			Ok(xs) => Ok(xs)
			_ => Ok([i])
		},
	)

	search : Graph, List((U64, U64)), Dict(U64, U64) -> Dict(U64, U64)
	search = |graph, queue, costs| match queue {
		[] => costs
		[(node, cost), .. as xs] => {
			nbrs = graph.get(node) ?? []

			(q2, c2) = nbrs.fold(
				(xs, costs.insert(node, cost)),
				|(q, c), nbr| match c.get(nbr) {
					Ok(_) => (q, c)
					_ => (q.append((nbr, cost + 1)), c.insert(nbr, cost + 1))
				},
			)

			search(graph, q2, c2)
		}
	}

	parse_graph : Str -> Graph
	parse_graph = |input| input.split_on("\n").fold_try(
		Dict.empty(),
		|g, line| {
			{ before: origin, after: nbrs } = line.split_first("-")?
			node = U64.from_str(origin)?
			neighbors = nbrs.split_on(",").map_try(U64.from_str)?

			Ok(neighbors.fold(g, |graph, nbr| add_edge(graph, node, nbr)))
		},
	) ?? crash "Failed to parse"

	sample_graph =
		\\7-8
		\\6-9,8
		\\1-4,6
		\\5-7,6,2
		\\9-2,4
		\\3-1
		\\8-3

	test2 = |input| {
		coords = get_coords(input)?
		result = solve(coords, [(11, 20), (10, 22), (12, 20)], 7)?
		Ok(result)
	}

	expect part1(sample_graph) == 6
	expect test2(sample_graph) == Ok((12, 22))
}
