import star.Fuzz
import star.Model
import star.Star
import Draw
import DrawSpace
import Exact

## The draw never says "try another seed" when a draw exists. `Draw.draw`
## shuffles until it finds a draw, and gives up after a fixed number of
## tries; `Exact` decides whether a draw exists at all.
##
## The search goes through every previous draw of five people (all 1,344)
## followed by the five and three newcomers, whom the bounds let through,
## and draws each with two seeds. The fuzz target follows draws of 5 to 8
## people with groups where people left and joined.
GiveUpModel := [].{

	five : List(Str)
	five = ["a", "b", "c", "d", "e"]

	seeds : List(U32)
	seeds = [0, 1]

	## The draw finds a draw that follows the rules and respects the previous one
	draws_well : List(Str), Draw.Assignments, U32 -> Bool
	draws_well = |people, previous, seed|
		match Draw.draw(people, previous, seed) {
			Ok(next) => Draw.is_valid(people, next) and Draw.respects_previous(previous, next)
			Err(_) => Bool.False
		}

	eight_machine : Model.Machine(List(Str), Str)
	eight_machine = {
		eight = five.concat(["f", "g", "h"])
		DrawSpace.machine(
			five,
			Dict.empty(),
			[
				Model.always(
					"a draw exists for five people and three newcomers, and the app finds one with every seed",
					|chosen| {
						if !DrawSpace.is_complete(five, chosen) {
							return Bool.True
						}
						previous = DrawSpace.assignments(five, chosen)
						Exact.find(eight, DrawSpace.last_of(previous)).is_ok() and seeds.all(|seed| draws_well(eight, previous, seed))
					},
				),
				Model.sometimes("a previous draw is complete", |chosen| DrawSpace.is_complete(five, chosen)),
				Model.at_rest("a draw may stop complete or at a dead end", |_| Bool.True),
			],
		)
	}

	eight_target = Model.explore_exact_target({
		name: "no-give-up-five-to-eight",
		machine: eight_machine,
		depth: 21,
		show_state: |chosen| Str.inspect(chosen),
		show_event: |name| name,
	})

	## People named "0", "1", ...
	people_for : U64 -> List(Str)
	people_for = |count| List.from_iter((0.U64).until(count)).map(|n| n.to_str())

	## A first draw of `first_size` people, then a group where the first
	## `leave` people left and `join` people joined. Sizes are reduced in the
	## property, because mutated examples skip the generator.
	Input : { first_size : U8, leave : U8, join : U8, seed : U32 }

	## A follow-up either draws, is refused by the bounds with no draw
	## possible, or gives up only when `Exact` agrees that no draw exists
	follow_up_test! : Input => Fuzz.Outcome
	follow_up_test! = |{ first_size, leave, join, seed }| {
		count = 5 + (first_size % 4).to_u64()
		first = people_for(count)
		previous = match Draw.draw(first, Dict.empty(), seed) {
			Ok(draw) => draw
			Err(err) => crash "the first draw failed: ${Str.inspect(err)}"
		}
		joiners = List.from_iter((0.U64).until((join % 3).to_u64())).map(|n| "new${n.to_str()}")
		next = first.drop_first((leave % 3).to_u64()).concat(joiners)
		if next.len() < Draw.min_people {
			return Fuzz.reject
		}
		if leave % 3 > 0 {
			Star.mark!("someone left")
		}
		if join % 3 > 0 {
			Star.mark!("someone joined")
		}
		match Draw.draw(next, previous, seed.bitwise_xor(1)) {
			Ok(draw) if Draw.is_valid(next, draw) and Draw.respects_previous(previous, draw) => {
				Star.mark!("a follow-up drew")
				Fuzz.keep
			}
			Ok(_) => crash "the follow-up broke a rule"
			Err(CannotAvoidPrevious(_)) | Err(NotEnoughNewPairings(_, _)) => {
				Star.mark!("the bounds refused a follow-up")
				Fuzz.keep
			}
			Err(GaveUp) =>
				match Exact.find(next, DrawSpace.last_of(previous)) {
					Ok(_) => crash "the draw gave up, but a draw exists"
					Err(NoDraw) => crash "the bounds let through a follow-up with no draw, and the draw gave up after searching"
				}
			Err(err) => crash "the follow-up failed: ${Str.inspect(err)}"
		}
	}

	follow_up_target = Fuzz.target_with!({
		examples: [
			Fuzz.example({ name: "same-seven", revision: "1", make: || { first_size: 2, leave: 0, join: 0, seed: 7 } }),
			Fuzz.example({ name: "seven-swap-one", revision: "1", make: || { first_size: 2, leave: 1, join: 1, seed: 7 } }),
			Fuzz.example({ name: "six-and-two-more", revision: "1", make: || { first_size: 1, leave: 0, join: 2, seed: 3 } }),
		],
		name: "no-give-up-follow-ups",
		generator: Fuzz.map2(Fuzz.map2(Fuzz.u8, Fuzz.u8, |first_size, leave| { first_size, leave }), Fuzz.map2(Fuzz.u8, Fuzz.u32, |join, seed| { join, seed }), |a, b| { first_size: a.first_size, leave: a.leave, join: b.join, seed: b.seed }),
		test!: follow_up_test!,
		show: |input| Str.inspect(input),
	}).with_goals(["someone left", "someone joined", "a follow-up drew", "the bounds refused a follow-up"])
}
