import star.Model
import Draw
import DrawSpace

## `Draw.is_valid` is the rule checker every other check trusts, so these
## searches check it against independent references over whole small worlds.
##
## - Every draw of 5 people that follows the rules (all 1,344 of them, as
##   `Exact` builds them) is accepted, and every draw one change away from one
##   (another recipient in one slot, or two of a giver's gifts swapped) is
##   refused.
## - Its two parts are checked over every input they can get for 5 people:
##   `receives_once` over every list of up to six names, an outsider
##   included, and `gives_properly` over every giver and four recipients.
CheckerModel := [].{

	five : List(Str)
	five = ["a", "b", "c", "d", "e"]

	## The draw with one slot given to someone else
	with_slot : List(Str), U64, Str -> List(Str)
	with_slot = |chosen, slot, name| chosen.take_first(slot).append(name).concat(chosen.drop_first(slot + 1))

	## Every draw one change away from this one: one slot given to someone
	## else, or two of one giver's gifts swapped. With five people each giver
	## already gives to everyone else, so only a swap keeps each giver's four
	## recipients distinct and tests who receives what.
	neighbors : List(Str), List(Str) -> List(List(Str))
	neighbors = |people, chosen| {
		count = people.len()
		slots = List.from_iter((0.U64).until(chosen.len()))
		changed = slots.join_map(|slot| people.keep_if(|name| chosen.get(slot) != Ok(name)).map(|name| with_slot(chosen, slot, name)))
		swapped = slots.join_map(
			|a|
				slots
					.keep_if(|b| b > a and b % count == a % count)
					.map(|b| with_slot(with_slot(chosen, a, chosen.get(b) ?? ""), b, chosen.get(a) ?? "")),
		)
		changed.concat(swapped)
	}

	## The valid draws of `people`, judged by `checker`
	draws_with : List(Str), (List(Str), Draw.Assignments -> Bool) -> Model.Machine(List(Str), Str)
	draws_with = |people, checker| DrawSpace.machine(
		people,
		Dict.empty(),
		[
			Model.always(
				"is_valid accepts every draw that follows the rules",
				|chosen| !DrawSpace.is_complete(people, chosen) or checker(people, DrawSpace.assignments(people, chosen)),
			),
			Model.always(
				"is_valid refuses every draw one change away from a valid one",
				|chosen| !DrawSpace.is_complete(people, chosen) or neighbors(people, chosen).all(|other| !checker(people, DrawSpace.assignments(people, other))),
			),
			Model.sometimes("a draw is complete", |chosen| DrawSpace.is_complete(people, chosen)),
			# A partial draw with no one left for its next slot is a dead end that a draw backs out of
			Model.at_rest("a draw may stop complete or at a dead end", |_| Bool.True),
		],
	)

	draws_machine : Model.Machine(List(Str), Str)
	draws_machine = draws_with(five, Draw.is_valid)

	draws_target = Model.explore_exact_target({
		name: "checker-accepts-valid-draws",
		machine: draws_machine,
		depth: 21,
		show_state: |chosen| Str.inspect(chosen),
		show_event: |name| name,
	})

	## The same machine for six people, walked by the fuzzer: too many draws
	## (1,128,960) to search one by one, so each input follows one path
	six_walk_target = Model.walk_target({
		name: "checker-six-walk",
		machine: draws_with(["a", "b", "c", "d", "e", "f"], Draw.is_valid),
		examples: [],
	})

	## Exactly one of each person, and nothing else
	is_one_each : List(Str), List(Str) -> Bool
	is_one_each = |people, received| received.len() == people.len() and people.all(|person| received.contains(person))

	## Every list of up to six names drawn from the five people and an outsider
	receives_with : (List(Str), List(Str) -> Bool) -> Model.Machine(List(Str), Str)
	receives_with = |checker| {
		init: [],
		enabled: |received| if (received.len() < 6) five.append("z") else [],
		step: |received, name| received.append(name),
		rules: [
			Model.always("receives_once means one gift for each person and no one else", |received| checker(five, received) == is_one_each(five, received)),
			Model.sometimes("someone receives once each", |received| is_one_each(five, received)),
			Model.at_rest("every list is six names long when it stops", |received| received.len() == 6),
		],
	}

	receives_machine : Model.Machine(List(Str), Str)
	receives_machine = receives_with(Draw.receives_once)

	receives_target = Model.explore_exact_target({
		name: "checker-receives-once",
		machine: receives_machine,
		depth: 7,
		show_state: |received| Str.inspect(received),
		show_event: |name| name,
	})

	## Four recipients, each differing from the giver and from each other,
	## checked pair by pair
	is_proper : Str, List(Str) -> Bool
	is_proper = |giver, names| {
		var $ok = names.len() == 4
		var $i = 0
		while $i < names.len() {
			if names.get($i) == Ok(giver) {
				$ok = Bool.False
			}
			var $j = $i + 1
			while $j < names.len() {
				if names.get($i) == names.get($j) {
					$ok = Bool.False
				}
				$j = $j + 1
			}
			$i = $i + 1
		}
		$ok
	}

	## A giver, then their four recipients, each any of the five people
	gives_with : (Str, Draw.Gifts(Str) -> Bool) -> Model.Machine(List(Str), Str)
	gives_with = |checker| {
		init: [],
		enabled: |names| if (names.len() < 5) five else [],
		step: |names, name| names.append(name),
		rules: [
			Model.always(
				"gives_properly means four different recipients other than the giver",
				|names|
					match names {
						[giver, small1, small2, big, book] => checker(giver, { small1, small2, big, book }) == is_proper(giver, [small1, small2, big, book])
						_ => Bool.True
					},
			),
			Model.sometimes(
				"someone gives properly",
				|names|
					match names {
						[giver, .. as rest] => is_proper(giver, rest)
						_ => Bool.False
					},
			),
			Model.at_rest("every giver has four recipients when it stops", |names| names.len() == 5),
		],
	}

	gives_machine : Model.Machine(List(Str), Str)
	gives_machine = gives_with(Draw.gives_properly)

	gives_target = Model.explore_exact_target({
		name: "checker-gives-properly",
		machine: gives_machine,
		depth: 6,
		show_state: |names| Str.inspect(names),
		show_event: |name| name,
	})
}

expect
	match Model.check(CheckerModel.receives_machine, { depth: 7 }).verdict {
		Holds(Exhausted) => Bool.True
		broken => crash Str.inspect(broken)
	}

expect
	match Model.check(CheckerModel.gives_machine, { depth: 6 }).verdict {
		Holds(Exhausted) => Bool.True
		broken => crash Str.inspect(broken)
	}

expect
	match Model.check(CheckerModel.draws_machine, { depth: 21 }).verdict {
		Holds(Exhausted) => Bool.True
		broken => crash Str.inspect(broken)
	}

# Each search catches a checker with one of its parts left out
expect {
	skips_receiving = |people, draw| draw.keys() == people and draw.to_list().all(|(giver, gifts)| Draw.gives_properly(giver, gifts))
	report = Model.check_mutants(
		CheckerModel.draws_machine,
		[{ name: "is_valid skips who receives", machine: CheckerModel.draws_with(CheckerModel.five, skips_receiving) }],
		{ depth: 21, key: |chosen| chosen },
	)
	report.all_killed
}

expect {
	at_least_once = |people, received| people.all(|person| received.contains(person))
	report = Model.check_mutants(
		CheckerModel.receives_machine,
		[{ name: "receives_once allows two of one gift", machine: CheckerModel.receives_with(at_least_once) }],
		{ depth: 7, key: |received| received },
	)
	report.all_killed
}

expect {
	allows_self = |_, gifts| Set.from_list(Draw.recipients(gifts)).len() == 4
	report = Model.check_mutants(
		CheckerModel.gives_machine,
		[{ name: "gives_properly allows giving to yourself", machine: CheckerModel.gives_with(allows_self) }],
		{ depth: 6, key: |names| names },
	)
	report.all_killed
}
