import star.Model
import Draw
import Exact

## Every draw that follows the rules, as a state machine for roc-star's
## `Model`. A state is the recipients chosen so far, slot by slot as `Exact`
## orders them; each event fills the next slot with someone `Exact` allows.
## The complete states a search reaches are exactly the valid draws.
DrawSpace := [].{

	## The draws of `people` that avoid last time's recipients in `last`,
	## checked by `rules`
	machine : List(Str), Dict(Str, List(Str)), List(Model.Rule(List(Str), Str, Bool)) -> Model.Machine(List(Str), Str)
	machine = |people, last, rules| {
		init: [],
		enabled: |chosen| Exact.candidates(people, last, chosen),
		step: |chosen, name| chosen.append(name),
		rules,
	}

	## Every slot is filled
	is_complete : List(Str), List(Str) -> Bool
	is_complete = |people, chosen| chosen.len() == people.len() * Exact.gift_count

	## A complete state as the draw it describes
	assignments : List(Str), List(Str) -> Draw.Assignments
	assignments = |people, chosen| {
		count = people.len()
		slot = |gift, index| chosen.get(gift * count + index) ?? ""
		var $draw = Dict.empty()
		var $index = 0
		for giver in people {
			$draw = $draw.insert(giver, { small1: slot(0, $index), small2: slot(1, $index), big: slot(2, $index), book: slot(3, $index) })
			$index = $index + 1
		}
		$draw
	}

	## A previous draw as `Exact` reads it
	last_of : Draw.Assignments -> Dict(Str, List(Str))
	last_of = |previous| Dict.from_list(previous.to_list().map(|(giver, gifts)| (giver, Draw.recipients(gifts))))
}
