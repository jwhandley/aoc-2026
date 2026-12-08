Day07 :: {}.{
	part1 : Str -> Str
	part1 = |input| {
		(x, y) = solve(input) ?? (0, 0)

		"${x.to_str()},${y.to_str()}"
	}

	part2 : Str -> Str
	part2 = |_input| "Check day7p2.py [until I manage to implement a solution by hand]"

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

	solve = |input| {
		tree = parse_input(input)?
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
	expect solve(sample_input) == Ok((10185, 13797))

}
