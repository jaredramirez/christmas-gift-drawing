app [target] {
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.12.0/7EmMX5DqWBktmkDiNwF9BQquac3AjPPZ66uM6nNNv1v9.tar.zst",
	rand: "https://github.com/kili-ilo/roc-random/releases/download/0.9.3/HoULZB8QzktiNPYSe9myzy9JQzm1nMbjDPVWoA63QpVf.tar.zst",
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

target = Star.suite([draw_target])
