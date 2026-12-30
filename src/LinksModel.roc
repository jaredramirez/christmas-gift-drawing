import star.Model
import Draw
import DrawSpace

## Each link tells a person, for each of their recipients, who gives that
## recipient the other three gifts. For every draw of five people (all
## 1,344), `Draw.other_givers` must name exactly those people, as a plain
## scan of the draw finds them, and `Draw.gift_givers` must invert the draw.
LinksModel := [].{

	five : List(Str)
	five = ["a", "b", "c", "d", "e"]

	## Who gives `recipient` the gift of this type, by scanning the draw
	giver_of : Draw.Assignments, Str, (Draw.Gifts(Str) -> Str) -> Try(Str, [NotFound])
	giver_of = |draw, recipient, gift_type|
		draw.to_list().find_first(|(_, gifts)| gift_type(gifts) == recipient).map_ok(|(giver, _)| giver).map_err(|_| NotFound)

	## The link for `giver` lists, under each of their gift types, the three
	## other gift types and who gives each of them to that recipient
	link_is_right : (Draw.Assignments, Draw.Gifts(Str) -> Try(Dict(Str, Dict(Str, Str)), [MissingGiver(Str)])), Draw.Assignments, Str, Draw.Gifts(Str) -> Bool
	link_is_right = |other_givers, draw, giver, gifts|
		match Draw.gift_givers(draw) {
			Err(_) => Bool.False
			Ok(givers) =>
				match other_givers(givers, gifts) {
					Err(_) => Bool.False
					Ok(others) =>
						others.len() == Draw.gift_types.len()
							and Draw.gift_types.all(
								|(name, to_recipient)| {
									recipient = to_recipient(gifts)
									expected = Draw.gift_types
										.keep_if(|(other, _)| other != name)
										.keep_oks(|(other, other_type)| giver_of(draw, recipient, other_type).map_ok(|other_giver| (other, other_giver)))
									match others.get(name) {
										Ok(listed) => listed == Dict.from_list(expected) and expected.len() == 3 and expected.all(|(_, other_giver)| other_giver != giver)
										Err(_) => Bool.False
									}
								},
							)
				}
		}

	## Every draw of five people, with links made by `other_givers`
	machine_with : (Draw.Assignments, Draw.Gifts(Str) -> Try(Dict(Str, Dict(Str, Str)), [MissingGiver(Str)])) -> Model.Machine(List(Str), Str)
	machine_with = |other_givers| DrawSpace.machine(
		five,
		Dict.empty(),
		[
			Model.always(
				"gift_givers inverts the draw",
				|chosen| {
					if !DrawSpace.is_complete(five, chosen) {
						return Bool.True
					}
					draw = DrawSpace.assignments(five, chosen)
					match Draw.gift_givers(draw) {
						Ok(givers) => draw.to_list().all(|(giver, gifts)| Draw.gift_types.all(|(_, gift_type)| givers.get(gift_type(gifts)).map_ok(gift_type) == Ok(giver)))
						Err(_) => Bool.False
					}
				},
			),
			Model.always(
				"every link names the three other givers of each recipient",
				|chosen| {
					if !DrawSpace.is_complete(five, chosen) {
						return Bool.True
					}
					draw = DrawSpace.assignments(five, chosen)
					draw.to_list().all(|(giver, gifts)| link_is_right(other_givers, draw, giver, gifts))
				},
			),
			Model.sometimes("a draw is complete", |chosen| DrawSpace.is_complete(five, chosen)),
			Model.at_rest("a draw may stop complete or at a dead end", |_| Bool.True),
		],
	)

	machine : Model.Machine(List(Str), Str)
	machine = machine_with(Draw.other_givers)

	target = Model.explore_exact_target({
		name: "links-name-other-givers",
		machine,
		depth: 21,
		show_state: |chosen| Str.inspect(chosen),
		show_event: |name| name,
	})
}

expect
	match Model.check(LinksModel.machine, { depth: 21 }).verdict {
		Holds(Exhausted) => Bool.True
		broken => crash Str.inspect(broken)
	}

# The search catches links that file the other givers under the wrong gift
expect {
	swapped = |givers, gifts| Draw.other_givers(givers, { ..gifts, small1: gifts.small2, small2: gifts.small1 })
	report = Model.check_mutants(
		LinksModel.machine,
		[{ name: "files small1 and small2 under each other", machine: LinksModel.machine_with(swapped) }],
		{ depth: 21, key: |chosen| chosen },
	)
	report.all_killed
}
