import star.Model
import Draw
import DrawSpace
import Exact

## When the counting bounds in `Draw.check_previous` refuse a follow-up draw
## up front, no draw could have followed the rules: `Exact` searches every
## draw and finds none. And the bounds refuse the same five or six people
## again, as the README says.
##
## The search covers every previous draw of five people (all 1,344), each
## followed by the same five and by the five and a newcomer. A fuzz walk
## covers previous draws of six people followed by the same six. Proving
## that no 7-person draw exists takes `Exact` seconds per case, so the
## 7-person refusals rest on the counting argument and the draw target.
RefusalModel := [].{

	five : List(Str)
	five = ["a", "b", "c", "d", "e"]

	## The bounds refuse, and `Exact` agrees that no draw exists
	refused_rightly : List(Str), Draw.Assignments -> Bool
	refused_rightly = |people, previous|
		match Draw.check_previous(people, previous) {
			Ok(_) => Bool.False
			Err(_) => Exact.find(people, DrawSpace.last_of(previous)) == Err(NoDraw)
		}

	## Every previous draw of `people`, each followed by every group in `follow_ups`
	machine : List(Str), List(List(Str)) -> Model.Machine(List(Str), Str)
	machine = |people, follow_ups| DrawSpace.machine(
		people,
		Dict.empty(),
		[
			Model.always(
				"the bounds refuse every follow-up, and no draw exists for any",
				|chosen| !DrawSpace.is_complete(people, chosen) or follow_ups.all(|next| refused_rightly(next, DrawSpace.assignments(people, chosen))),
			),
			Model.sometimes("a previous draw is complete", |chosen| DrawSpace.is_complete(people, chosen)),
			Model.at_rest("a draw may stop complete or at a dead end", |_| Bool.True),
		],
	)

	five_machine : Model.Machine(List(Str), Str)
	five_machine = machine(five, [five, five.append("f")])

	five_target = Model.explore_exact_target({
		name: "refusals-after-five",
		machine: five_machine,
		depth: 21,
		show_state: |chosen| Str.inspect(chosen),
		show_event: |name| name,
	})

	six_walk_target = Model.walk_target({
		name: "refusals-after-six-walk",
		machine: machine(["a", "b", "c", "d", "e", "f"], [["a", "b", "c", "d", "e", "f"]]),
		examples: [],
	})
}

# The rule can fail: five previous people and three newcomers have room to
# draw again, so the bounds do not refuse them and the search says so
expect {
	accepts_eight = RefusalModel.machine(RefusalModel.five, [RefusalModel.five.concat(["f", "g", "h"])])
	match Model.check(accepts_eight, { depth: 21 }).verdict {
		Violated(_) => Bool.True
		other => crash "expected the eight-person follow-ups to be drawable, got ${Str.inspect(other)}"
	}
}
