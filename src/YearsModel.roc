import star.Model
import Draw

## The app over several years: each year the group draws, someone joins, or
## someone leaves. Every draw must follow the rules and respect last year's,
## and every refusal must be one the app explains, never a bug or a "try
## another seed".
##
## The search starts from seven people with no previous draw and visits
## every sequence of five events: a draw with seed 0 or 1, one of two
## newcomers joining, or anyone leaving.
YearsModel := [].{

	## How the last draw went
	Outcome : [NotYet, Drew, Explained(Str), Broke(Str)]

	## This year's people, last year's draw as each giver followed by their
	## four recipients, and how the last draw went
	State : { people : List(Str), previous : List(List(Str)), outcome : Outcome }

	Event : [Draw(U32), Join(Str), Leave(Str)]

	start : List(Str)
	start = ["a", "b", "c", "d", "e", "f", "g"]

	newcomers : List(Str)
	newcomers = ["h", "i"]

	previous_of : List(List(Str)) -> Draw.Assignments
	previous_of = |rows|
		Dict.from_list(
			rows.keep_oks(
				|row|
					match row {
						[giver, small1, small2, big, book] => Ok((giver, { small1, small2, big, book }))
						_ => Err(NotARow)
					},
			),
		)

	rows_of : Draw.Assignments -> List(List(Str))
	rows_of = |draw| draw.to_list().map(|(giver, gifts)| [giver].concat(Draw.recipients(gifts)))

	## One year's draw, made with `draw`
	draw_step : (List(Str), Draw.Assignments, U32 -> Try(Draw.Assignments, Draw.DrawErr)), State, U32 -> State
	draw_step = |draw, state, seed| {
		previous = previous_of(state.previous)
		match draw(state.people, previous, seed) {
			Ok(next) if Draw.is_valid(state.people, next) and Draw.respects_previous(previous, next) => { ..state, previous: rows_of(next), outcome: Drew }
			Ok(next) => { ..state, outcome: Broke("the draw broke a rule: ${Str.inspect(next)}") }
			Err(TooFewPeople(_)) => { ..state, outcome: Explained("too few people") }
			Err(CannotAvoidPrevious(_)) | Err(NotEnoughNewPairings(_, _)) => { ..state, outcome: Explained("the bounds refused") }
			Err(err) => { ..state, outcome: Broke(Str.inspect(err)) }
		}
	}

	## The years, with the draw made by `draw`
	machine_with : (List(Str), Draw.Assignments, U32 -> Try(Draw.Assignments, Draw.DrawErr)) -> Model.Machine(State, Event)
	machine_with = |draw| {
		init: { people: start, previous: [], outcome: NotYet },
		enabled: |state| {
			joins = newcomers.keep_if(|name| !state.people.contains(name)).map(|name| Join(name))
			leaves = if (state.people.len() > 4) state.people.map(|name| Leave(name)) else []
			[Draw(0), Draw(1)].concat(joins).concat(leaves)
		},
		step: |state, event|
			match event {
				Draw(seed) => draw_step(draw, state, seed)
				Join(name) => { ..state, people: state.people.append(name) }
				Leave(name) => { ..state, people: state.people.drop_if(|person| person == name) }
			},
		rules: [
			Model.always(
				"every draw follows the rules and respects last year's, or is refused with a reason",
				|state|
					match state.outcome {
						Broke(_) => Bool.False
						_ => Bool.True
					},
			),
			Model.step_sometimes(
				"a draw follows someone leaving",
				|{ before, event, after }|
					match event {
						Draw(_) => after.outcome == Drew and !before.previous.is_empty() and before.previous.any(|row| !before.people.contains(row.first() ?? ""))
						_ => Bool.False
					},
			),
			Model.step_sometimes(
				"a draw follows someone joining",
				|{ before, event, after }|
					match event {
						Draw(_) => after.outcome == Drew and before.people.any(|name| newcomers.contains(name)) and !before.previous.is_empty()
						_ => Bool.False
					},
			),
			Model.sometimes("the bounds refuse a draw", |state| state.outcome == Explained("the bounds refused")),
			Model.sometimes("a group is too small to draw", |state| state.outcome == Explained("too few people")),
		],
	}

	machine : Model.Machine(State, Event)
	machine = machine_with(Draw.draw)

	target = Model.explore_exact_target({
		name: "years",
		machine,
		depth: 5,
		show_state: |state| Str.inspect(state),
		show_event: |event| Str.inspect(event),
		events: [Draw(0), Draw(1), Join("h"), Leave("a")],
	})

	## Longer histories, one path per fuzz input
	walk_target = Model.walk_target({ name: "years-walk", machine, examples: [] })

	## The draw as it was before departures were allowed: it stopped with an
	## error whenever the previous draw named someone who is not here
	refuses_departures : List(Str), Draw.Assignments, U32 -> Try(Draw.Assignments, Draw.DrawErr)
	refuses_departures = |people, previous, seed|
		if Draw.departed(people, previous).is_empty() {
			Draw.draw(people, previous, seed)
		} else {
			Err(GaveUp)
		}

	## A draw that forgets last year
	forgets_last_year : List(Str), Draw.Assignments, U32 -> Try(Draw.Assignments, Draw.DrawErr)
	forgets_last_year = |people, _, seed| Draw.draw(people, Dict.empty(), seed)
}

# The search catches a draw that refuses after someone leaves, and one that
# forgets last year, each with a short trace
expect {
	report = Model.check_mutants(
		YearsModel.machine,
		[
			{ name: "refuses after someone leaves", machine: YearsModel.machine_with(YearsModel.refuses_departures) },
			{ name: "forgets last year", machine: YearsModel.machine_with(YearsModel.forgets_last_year) },
		],
		{ depth: 3, key: |state| state },
	)
	report.killed == 2
		and Model.mutant_trace(report, "refuses after someone leaves") == Ok([Draw(0), Leave("a"), Draw(0)])
		and Model.mutant_trace(report, "forgets last year") == Ok([Draw(0), Draw(0)])
}
