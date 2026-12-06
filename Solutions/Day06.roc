Day06 :: {}.{
	part1 : Str -> U64
	part1 = |input| {
		graph = parse_graph(input)

		dbg sqrt(graph.len())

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
		graph = parse_graph(input)

		size = sqrt(graph.len())

		degree = degrees(graph)
		corners = degree.keep_if(|(_k, v)| v == 2).keys()
		dists = corners.map(|n| (n, search(graph, [(n, 0)], Dict.from_list([(n, 0)])))) |> Dict.from_list

		# Start with corner[0] == (0, 0)
		# dists[0] is therefore x + y for all points
		# The node with the highest dist[0] is the other corner, i.e. (size-1, size-1)
		# The other corners are (size-1, 0) and (0, size-1)
		#

		top_left = corners.first() ?? 0
		bottom_right = corners.find_first(
			|c| {
				cost = dists.get(top_left) ?? Dict.empty()
				cost.get(c).catch(|_| False, |v| v == 2 * size - 2)
			},
		) ?? 0

		top_right = corners.find_first(|c| c != top_left and c != bottom_right) ?? 0

		coords = graph.keys().map(
			|node| {
				d_top_left = dists.get(top_left) ?? Dict.empty()
				d_top_right = dists.get(top_right) ?? Dict.empty()

				a = U64.to_i128(d_top_left.get(node) ?? 0)
				b = U64.to_i128(d_top_right.get(node) ?? 0)

				x = (a - b + size.to_i128() - 1) / 2
				y = (a + b - (size.to_i128() - 1)) / 2
				(node, (x, y))
			},
		)
			|> Dict.from_list

		p1 = coords.get(1) ?? crash "Unreachable"
		p2 = coords.get(2) ?? crash "Unreachable"
		p3 = coords.get(3) ?? crash "Unreachable"

		t1 = (47, 30)
		t2 = (29, 59)
		t3 = (56, 35)

		(m, t) = find_transform([p1, p2, p3], [t1, t2, t3])
		(dx, dy) = t
		p = coords.get(2026) ?? crash "Bad"
		(x, y) = m(p)

		result = (x + dx, y + dy)

		dbg { m: m((1, 1)), t, result }

		# dbg { top_left, bottom_right, top_right, coords }

		(result.0 * 100 + result.1).to_u64_wrap()
	}

	find_transform = |froms, tos| {
		p1 = froms.first() ?? crash ""
		pt = tos.first() ?? crash ""
		for m in rotations {
			t = translation(m(p1), pt)

			ts = List.map2(
				froms,
				tos,
				|p, target| {
					translation(m(p), target)
				},
			)
			dbg { ts, t, m: m((1, 1)), froms, tos }
			if (ts.all(|x| x == t)) return (m, t)
		}

		(|_| (1, 1), (0, 0))
	}

	rotations : List((I128, I128) -> (I128, I128))
	rotations = [|(x, y)| (x, y), |(x, y)| (-x, y), |(x, y)| (x, -y), |(x, y)| (-x, -y), |(x, y)| (y, x), |(x, y)| (-y, x), |(x, y)| (y, -x), |(x, y)| (-y, -x)]

	translation : (I128, I128), (I128, I128) -> (I128, I128)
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

	expect part1(sample_graph) == 6
	expect part2(sample_graph) == 1222
}
