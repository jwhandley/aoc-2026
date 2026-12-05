Day05 :: {}.{
	part1 : Str -> U64
	part1 = |input| input
		|> parse_input
		|> search(0, 3, Set.empty())
		|> Set.to_list
		|> List.sum

	part2 : Str -> U64
	part2 = |input| input |> parse_input |> solve

	search : Set(Instruction), U64, U64, Set(U64) -> Set(U64)
	search = |instructions, current, depth, answers| if depth == 0 {
		answers
	} else {
		instructions.map(
			|i| match i {
				Push(n) => current * 10 + n
				Mul(n) => current * n
				Div(n) => current / n
				Map(from, to) => replace_digits(current, from, to)
				Oct => to_octal(current)
				Bksp => current / 10
			},
		).keep_if(|v| v != 0 and !answers.contains(v))
			.join_map(|v| search(instructions, v, depth - 1, answers.insert(v)))
	}

	solve : Set(Instruction) -> U64
	solve = |instructions| search2(instructions, Set.empty(), [0])

	search2 : Set(Instruction), Set(U64), List(U64) -> U64
	search2 = |instructions, seen, queue| match queue {
		[] => seen.to_list().sum()
		[current, .. as rest] => {
			(q2, seen2) = instructions.fold(
				(rest, seen),
				|(q, s), i| {
					next = match i {
						Push(n) => current * 10 + n
						Mul(n) => current * n
						Div(n) => current / n
						Map(from, to) => replace_digits(current, from, to)
						Oct => to_octal(current)
						Bksp => current / 10
					}

					if !s.contains(next) and to_digits(next).len() <= 4 {
						(q.append(next), s.insert(next))
					} else {
						(q, s)
					}
				},
			)

			search2(instructions, seen2, q2)
		}
	}

	replace_digits : U64, U64, U64 -> U64
	replace_digits = |num, from, to| to_digits(num).map(
		|d| if d == from {
			to
		} else {
			d
		},
	).fold(0, |acc, next| acc * 10 + next)

	to_octal : U64 -> U64
	to_octal = |num| {
		var $n = num
		var $result = 0
		var $place = 1

		while $n > 0 {
			$result = $result + ($n % 8) * $place
			$place = $place * 10
			$n = $n / 8
		}

		$result
	}

	to_digits : U64 -> List(U64)
	to_digits = |num| {
		if (num == 0) return [0]
		var $n = num
		var $result = []

		while $n > 0 {
			$result = $result.prepend($n % 10)
			$n = $n / 10
		}

		$result
	}

	Instruction : [Push(U64), Mul(U64), Div(U64), Map(U64, U64), Oct, Bksp]

	sample_input : Set(Instruction)
	sample_input = Set.from_list([Push(9), Mul(9), Div(2), Map(1, 9), Oct, Bksp])

	parse_input : Str -> Set(Instruction)
	parse_input = |input| input.split_on(" ").map(
		|p| match p {
			"[*${a}]" => {
				x = U64.from_str(a) ?? crash "Unable to parse number"
				Mul(x)
			}
			"[/${a}]" => {
				x = U64.from_str(a) ?? crash "Unable to parse number"
				Div(x)
			}
			"[${a}->${b}]" => {
				x = U64.from_str(a) ?? crash "Unable to parse number"
				y = U64.from_str(b) ?? crash "Unable to parse number"

				Map(x, y)
			}
			"[oct]" => Oct
			"[bksp]" => Bksp

			"[${a}]" => {
				x = U64.from_str(a) ?? 1
				Push(x)
			}
			_ => crash ("Unexpected puzzle input")
		},
	)
		|> Set.from_list

	combinations : List(a), U64 -> List(List(a))
	combinations = |items, k| match (items, k) {
		([], _) => []
		(_, 0) => [[]]
		([.. as xs, x], n) => combinations(xs, n).concat(combinations(xs, n - 1).map(|c| c.append(x)))
	}

	expect parse_input("[9] [*9] [/2] [1->9] [oct] [bksp]") == sample_input
	expect parse_input("[oct] [bksp] [0->2] [*7] [9] [/2] [8] [1->9] [*5]") == Set.from_list([Oct, Bksp, Map(0, 2), Mul(7), Push(9), Div(2), Push(8), Map(1, 9), Mul(5)])
	expect part1("[9] [*9] [/2] [1->9] [oct] [bksp]") == 4268
	expect 81.U64 / 10 == 8
	expect to_octal(123) == 173
	expect to_octal(173) == 255
	expect to_digits(123) == [1, 2, 3]
	expect replace_digits(101, 1, 8) == 808
	expect replace_digits(102, 1, 8) == 802
	expect replace_digits(0, 0, 8) == 8
	expect part2("[9] [*9] [/2] [1->9] [oct] [bksp]") == 35332647
}
