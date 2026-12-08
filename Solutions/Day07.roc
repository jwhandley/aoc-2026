Day07 :: {}.{
	part1 : Str -> U64
	part1 = |input| {
		(x, y) = solve1(input) ?? (0, 0)

		dbg { x, y }

		(x * 100 + y).to_u64_wrap()
	}

	part2 : Str -> U64
	part2 = |input| {
		graph = parse_input2(input) ?? Dict.empty()

		test = interpret2(graph, "NP", Set.empty())
		dbg test

		0
	}

	Instruction : [At(I32, I32), From(I32, I32, Str), Between(Str, Str)]

	parse_input : Str -> Try(Dict(Str, Instruction), _)
	parse_input = |input| input.split_on("\n").map_try(
		|line| {
			{ before: node, after: s } = line.split_first(" is ")?

			instruction = match s {
				"at ${a},${b}" => {
					x = I32.from_str(a)?
					y = I32.from_str(b)?

					Ok(At(x, y))
				}
				"${a},${b} from ${c}" => {
					x = I32.from_str(a)?
					y = I32.from_str(b)?

					Ok(From(x, y, c))
				}
				"between ${a} and ${b}" => Ok(Between(a, b))
				_ => Err(UnexpectedPattern)
			}?

			Ok((node, instruction))
		},
	).map_ok(Dict.from_list)

	interpret : Dict(Str, Instruction), Str -> Try((I32, I32), _)
	interpret = |tree, node| {
		instruction = tree.get(node)?
		match instruction {
			At(x, y) => Ok((x, y))
			Between(a, b) => {
				(x1, y1) = interpret(tree, a)?
				(x2, y2) = interpret(tree, b)?

				Ok(((x1 + x2) / 2, (y1 + y2) / 2))
			}
			From(dx, dy, nbr) => {
				(x0, y0) = interpret(tree, nbr)?

				Ok((x0 + dx, y0 + dy))
			}
		}
	}

	Graph : Dict(Str, List(Instruction))

	add_edges : Graph, List((Str, Instruction)) -> Graph
	add_edges = |graph, edges| edges.fold(
		graph,
		|acc, (node, edge)| acc.update(
			node,
			|nbrs| match nbrs {
				Ok(n) => Ok(n.append(edge))
				Err(_) => Ok([edge])
			},
		),
	)

	parse_input2 : Str -> Try(Graph, _)
	parse_input2 = |input| input.split_on("\n").fold_try(
		Dict.empty(),
		|acc, line| {
			{ before: node, after: s } = line.split_first(" is ")?

			instructions = match s {
				"at ${a},${b}" => {
					x = I32.from_str(a)?
					y = I32.from_str(b)?

					Ok([(node, At(x, y))])
				}
				"${a},${b} from ${c}" => {
					x = I32.from_str(a)?
					y = I32.from_str(b)?

					Ok([(node, From(x, y, c)), (c, From(-x, -y, node))])
				}
				"between ${a} and ${b}" => Ok([(node, Between(a, b))])
				_ => Err(UnexpectedPattern)
			}?

			next = add_edges(acc, instructions)
			Ok(next)
		},
	)

	interpret2 : Graph, Str, Set(Str) -> Try((I32, I32), _)
	interpret2 = |graph, node, seen| {
		if (seen.contains(node)) return Err(Visited)
		dbg node
		instructions = graph.get(node)?
		instructions.keep_oks(
			|instruction|

				match instruction {
					At(x, y) => Ok((x, y))
					Between(a, b) => {
						(x1, y1) = interpret2(graph, a, seen.insert(node))?
						(x2, y2) = interpret2(graph, b, seen.insert(node))?

						Ok(((x1 + x2) / 2, (y1 + y2) / 2))
					}
					From(dx, dy, nbr) => {
						(x0, y0) = interpret2(graph, nbr, seen.insert(node))?

						Ok((x0 + dx, y0 + dy))
					}
				},
		).first()
	}

	solve1 = |input| {
		tree = parse_input(input)?
		dbg "Part 1"
		interpret(tree, "SHOVEL")
	}

	sample_input =
		\\A is at 10606,13707
		\\B is +17,-161 from A
		\\C is -91,+60 from D
		\\E is at 10379,13888
		\\G is +0,-0 from H
		\\SHOVEL is between F and C
		\\F is at 9960,13817
		\\D is between E and B

	expect parse_input(sample_input) == Ok(Dict.from_list([("A", At(10606, 13707)), ("B", From(17, -161, "A")), ("C", From(-91, 60, "D")), ("E", At(10379, 13888)), ("G", From(0, 0, "H")), ("SHOVEL", Between("F", "C")), ("F", At(9960, 13817)), ("D", Between("E", "B"))]))
	expect solve1(sample_input) == Ok((10185, 13797))

}
