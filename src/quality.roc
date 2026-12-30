app [target] {
	rand: "https://github.com/kili-ilo/roc-random/releases/download/0.9.3/HoULZB8QzktiNPYSe9myzy9JQzm1nMbjDPVWoA63QpVf.tar.zst",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.12.0/7EmMX5DqWBktmkDiNwF9BQquac3AjPPZ66uM6nNNv1v9.tar.zst",
}

import star.Fuzz
import star.Star
import Draw

## People named "0", "1", ...
people_for : U64 -> List(Str)
people_for = |count| List.from_iter((0.U64).until(count)).map(|n| n.to_str())

## Raw fuzz input; `extra_people` is reduced to 0 to 7 people over the minimum
## inside the property, because mutated examples skip the generator
DrawInput : { seed : U32, extra_people : U8 }

## A draw is valid and inverts correctly, and follow-up draws with the same
## people or one more respect it as the previous draw
draw_test! : DrawInput => Fuzz.Outcome
draw_test! = |{ seed, extra_people }| {
	count = Draw.min_people + (extra_people % 8).to_u64()
	people = people_for(count)
	previous = match Draw.draw(people, Dict.empty(), seed) {
		Ok(assignments) => assignments
		Err(err) => crash "draw failed: ${Str.inspect(err)}"
	}
	if !Draw.is_valid(people, previous) {
		crash "draw broke a gift rule"
	}

	givers = match Draw.gift_givers(previous) {
		Ok(inverted) => inverted
		Err(err) => crash "gift_givers failed: ${Str.inspect(err)}"
	}
	inverts = previous.to_list().all(
		|(giver, gifts)|
			Draw.gift_types.all(|(_, gift_type)| givers.get(gift_type(gifts)).map_ok(gift_type) == Ok(giver)),
	)
	if !inverts {
		crash "gift_givers did not invert the draw"
	}

	# Same people again next year, and with one person joining
	check_follow_up!(people, previous, seed.bitwise_xor(1))
	check_follow_up!(people_for(count + 1), previous, seed.bitwise_xor(2))
	Fuzz.keep
}

## A follow-up draw is either valid or rejected by the counting bounds. The
## bounds must reject every follow-up to fewer than 7 previous people: with the
## same 6, each giver has only 1 new recipient; with a newcomer, all 6 need them
## but they receive only 4 gifts.
check_follow_up! : List(Str), Draw.Assignments, U32 => {}
check_follow_up! = |people, previous, seed| {
	previous_count = previous.len()
	match Draw.draw(people, previous, seed) {
		Ok(_) if previous_count < 7 => crash "a follow-up to ${previous_count.to_str()} people should be impossible"
		Ok(next) if Draw.is_valid(people, next) and Draw.respects_previous(previous, next) => Star.mark!("a follow-up draw succeeded")
		Ok(_) => crash "follow-up draw broke a rule"
		Err(CannotAvoidPrevious(_)) | Err(NotEnoughNewPairings(_, _)) if previous_count < 7 => Star.mark!("the counting bounds refused a follow-up")
		Err(err) => crash "follow-up from ${previous_count.to_str()} to ${List.len(people).to_str()} people failed: ${Str.inspect(err)}"
	}
}

draw_target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "smallest", revision: "1", make: || { seed: 0, extra_people: 0 } }),
		Fuzz.example({ name: "family-size", revision: "1", make: || { seed: 42, extra_people: 4 } }),
	],
	name: "draw",
	generator: Fuzz.map2(Fuzz.u32, Fuzz.u8, |seed, extra_people| { seed, extra_people }),
	test!: draw_test!,
	show: |input| Str.inspect(input),
}).with_goals(["a follow-up draw succeeded", "the counting bounds refused a follow-up"])

## Names a person might type, including near-duplicates and blanks
name_pool : List(Str)
name_pool = ["Bob", "bob", "Bob ", " Bob", "BOB", "", "  ", "Eve", "Ann", "Cal", "Dee", "Fay", "Gus"]

## Each input byte picks a name from `name_pool`
names_from : List(U8) -> List(Str)
names_from = |picks| picks.map(|pick| name_pool.get((pick.to_u64() % name_pool.len())) ?? "")

## The same person's name, as a person reading the links would see it
person_key : Str -> Str
person_key = |name| name.trim().with_ascii_lowercased()

## A draw only accepts names that each name a different, visible person
names_test : List(U8) -> Fuzz.Outcome
names_test = |picks| {
	names = names_from(picks)
	keys = names.map(person_key)
	distinct = Set.from_list(keys).len() == names.len()
	visible = names.all(|name| !name.trim().is_empty() and name.trim() == name)
	match Draw.draw(names, Dict.empty(), 0) {
		Ok(_) if !distinct => crash "the draw treated the same person as two: ${Str.inspect(names)}"
		Ok(_) if !visible => crash "the draw accepted a blank or padded name: ${Str.inspect(names)}"
		Ok(_) => Fuzz.keep
		Err(DuplicateNames(_)) if !distinct => Fuzz.keep
		Err(InvalidNames(_)) if !visible => Fuzz.keep
		Err(TooFewPeople(_)) => Fuzz.keep
		Err(err) => crash "the draw refused ${Str.inspect(names)} with ${Str.inspect(err)}"
	}
}

names_target = Fuzz.target_with({
	examples: [
		Fuzz.example({ name: "distinct", revision: "1", make: || [7, 8, 9, 10, 11] }),
		# Found by exploring: two spellings of Bob were drawn as two people
		Fuzz.example({ name: "same-person-twice", revision: "1", make: || [7, 8, 4, 6, 0] }),
	],
	name: "names",
	generator: Fuzz.list(Fuzz.u8, 8),
	test: names_test,
	show: |picks| Str.inspect(names_from(picks)),
})

## The people in this year's draw for the previous-draw target
this_year : List(Str)
this_year = ["A", "B", "C", "D", "E", "F", "G"]

## Who a previous draw may name: this year's people, and X and Y, who left
previous_pool : List(Str)
previous_pool = this_year.concat(["X", "Y"])

## Every five bytes give one giver and their four recipients, all picked from
## `previous_pool`
previous_from : List(U8) -> Draw.Assignments
previous_from = |bytes| {
	pick = |byte| previous_pool.get(byte.to_u64() % previous_pool.len()) ?? ""
	var $previous = Dict.empty()
	var $rest = bytes
	while $rest.len() >= 5 {
		chunk = $rest.take_first(5).map(pick)
		$rest = $rest.drop_first(5)
		match chunk {
			[giver, small1, small2, big, book] => {
				$previous = $previous.insert(giver, { small1, small2, big, book })
			}
			_ => {}
		}
	}
	$previous
}

## A giver's previous gifts follow the rules for one giver
gives_properly : (Str, Draw.Gifts(Str)) -> Bool
gives_properly = |(giver, gifts)| {
	names = Draw.recipients(gifts)
	!names.contains(giver) and Set.from_list(names).len() == names.len()
}

## A follow-up draw refuses a previous draw that breaks the rules for a giver,
## and otherwise follows the rules and respects it, or explains why it cannot
previous_test : List(U8) -> Fuzz.Outcome
previous_test = |bytes| {
	previous = previous_from(bytes)
	well_formed = previous.to_list().all(gives_properly)
	match Draw.draw(this_year, previous, 0) {
		Ok(_) if !well_formed => crash "the draw accepted a previous draw that breaks the rules: ${Str.inspect(previous)}"
		Ok(next) if Draw.is_valid(this_year, next) and Draw.respects_previous(previous, next) => Fuzz.keep
		Ok(_) => crash "the draw broke a rule"
		Err(InvalidPrevious(_)) if !well_formed => Fuzz.keep
		Err(CannotAvoidPrevious(_)) | Err(NotEnoughNewPairings(_, _)) | Err(GaveUp) if well_formed => Fuzz.keep
		Err(err) => crash "the draw refused ${Str.inspect(previous)} with ${Str.inspect(err)}"
	}
}

previous_target = Fuzz.target_with({
	examples: [
		Fuzz.example({ name: "one-giver", revision: "1", make: || [0, 1, 2, 3, 4] }),
		# Found by exploring: A gave all four gifts to A
		Fuzz.example({ name: "gave-to-self", revision: "1", make: || [0, 0, 0, 0, 0] }),
		# Found by exploring: X, who left, stopped the draw
		Fuzz.example({ name: "giver-left", revision: "1", make: || [7, 0, 1, 2, 3] }),
		Fuzz.example({ name: "recipient-left", revision: "1", make: || [0, 8, 1, 2, 3] }),
	],
	name: "previous",
	generator: Fuzz.list(Fuzz.u8, 40),
	test: previous_test,
	show: |bytes| Str.inspect(previous_from(bytes)),
})

target = Star.suite([draw_target, names_target, previous_target])
