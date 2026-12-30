import rand.Random

## Gift assignment: each person gives and receives one gift of each type, with
## four different recipients and no one giving to themselves.
Draw := [].{

	## One person of each gift type
	Gifts(p) : { small1 : p, small2 : p, big : p, book : p }

	## For each giver, who they give each gift type to
	Assignments : Dict(Str, Gifts(Str))

	DrawErr : [
		TooFewPeople(U64),
		InvalidNames(List(Str)),
		DuplicateNames(List(Str)),
		InvalidPrevious(List(Str)),
		CannotAvoidPrevious(List(Str)),
		NotEnoughNewPairings(U64, U64),
		GaveUp,
		MissingRecipient(Str),
	]

	## The fewest people that can each give to four different others
	min_people : U64
	min_people = 5

	## The most people anyone may give to again from the previous draw
	max_repeat_recipients : U64
	max_repeat_recipients = 2

	## Whole draws to try before giving up on the repeat limit
	max_draws : U64
	max_draws = 1000

	## Shuffles to try for one gift type before restarting the whole draw
	max_shuffles : U64
	max_shuffles = 10_000

	## Each gift type's name and field, in the order they are drawn
	gift_types : List((Str, (Gifts(Str) -> Str)))
	gift_types = [
		("small1", |gifts| gifts.small1),
		("small2", |gifts| gifts.small2),
		("big", |gifts| gifts.big),
		("book", |gifts| gifts.book),
	]

	recipients : Gifts(p) -> List(p)
	recipients = |gifts| [gifts.small1, gifts.small2, gifts.big, gifts.book]

	## The giver gives to four different people, none of them themselves
	gives_properly : Str, Gifts(Str) -> Bool
	gives_properly = |giver, gifts| {
		names = recipients(gifts)
		!names.contains(giver) and Set.from_list(names).len() == names.len()
	}

	## Pair each item with its neighbor, and the last item with the first
	##
	##     make_pairs([1, 2, 3]) == [(1, 2), (2, 3), (3, 1)]
	make_pairs : List(a) -> List((a, a))
	make_pairs = |list|
		match list {
			[] => []
			[first, ..] => {
				rotated = list.drop_first(1).append(first)
				list.map2(rotated, |a, b| (a, b))
			}
		}

	## Draw gifts for the people, so that no one gives the same gift type to the
	## same person as in the previous draw, and no one gives to more than
	## `max_repeat_recipients` of their previous recipients.
	##
	## The same seed, people in the same order, and previous draw give the same
	## assignments.
	draw : List(Str), Assignments, U32 -> Try(Assignments, DrawErr)
	draw = |people, previous, seed| {
		count = List.len(people)
		if count < min_people {
			return Err(TooFewPeople(count))
		}

		invalid = people.keep_if(|name| name.is_empty() or name.trim() != name)
		if !invalid.is_empty() {
			return Err(InvalidNames(invalid))
		}

		duplicates = repeated(people)
		if !duplicates.is_empty() {
			return Err(DuplicateNames(duplicates))
		}

		# Names from last year match this year's spelling, ignoring case
		last_year = respelled(people, previous)

		# Each previous giver gave four different people, none of them themselves
		misgiven = last_year.to_list().keep_if(|(giver, gifts)| !gives_properly(giver, gifts)).map(|(giver, _)| giver)
		if !misgiven.is_empty() {
			return Err(InvalidPrevious(misgiven))
		}

		# People who left give nothing this year, and no one can give to them again
		staying = Dict.from_list(last_year.to_list().keep_if(|(giver, _)| people.contains(giver)))
		check_previous(people, staying)?
		draw_valid(people, staying, Random.seed(seed))
	}

	## The previous draw with each name written as the matching person writes
	## it, ignoring ASCII case, so a name whose capitals changed is not taken
	## for someone who left
	respelled : List(Str), Assignments -> Assignments
	respelled = |people, previous| {
		by_key = Dict.from_list(people.map(|person| (person.with_ascii_lowercased(), person)))
		spell = |name| by_key.get(name.with_ascii_lowercased()) ?? name
		Dict.from_list(previous.to_list().map(|(giver, gifts)| (spell(giver), { small1: spell(gifts.small1), small2: spell(gifts.small2), big: spell(gifts.big), book: spell(gifts.book) })))
	}

	## The names in the previous draw that are not among the people, in the
	## order they first appear. The draw ignores what they gave.
	departed : List(Str), Assignments -> List(Str)
	departed = |people, previous| {
		var $gone = []
		for name in respelled(people, previous).to_list().join_map(|(giver, gifts)| [giver].concat(recipients(gifts))) {
			if !people.contains(name) and !$gone.contains(name) {
				$gone = $gone.append(name)
			}
		}
		$gone
	}

	## The names that name the same person as another, ignoring ASCII case, as
	## written and in the order they first repeat
	repeated : List(Str) -> List(Str)
	repeated = |names| {
		var $first = Dict.empty()
		var $repeats = []
		for name in names {
			key = name.with_ascii_lowercased()
			match $first.get(key) {
				Ok(first) => {
					for same in [first, name] {
						if !$repeats.contains(same) {
							$repeats = $repeats.append(same)
						}
					}
				}
				Err(_) => {
					$first = $first.insert(key, name)
				}
			}
		}
		$repeats
	}

	## Reject previous draws that leave no room for a new one, using counting
	## bounds every valid draw must meet. Passing them does not guarantee a draw
	## exists: each gift type must be one cycle through everyone, and deciding
	## that exactly is the Hamiltonian cycle problem.
	check_previous : List(Str), Assignments -> Try({}, [CannotAvoidPrevious(List(Str)), NotEnoughNewPairings(U64, U64)])
	check_previous = |people, previous| {
		gifts_each = List.len(gift_types)
		needed_per_giver = gifts_each - max_repeat_recipients
		new_recipients = |giver|
			match previous.get(giver) {
				Ok(gifts) => people.keep_if(|person| person != giver and !recipients(gifts).contains(person))
				Err(_) => people.keep_if(|person| person != giver)
			}
		givers_with_previous = people.keep_if(|giver| previous.contains(giver))

		# Each giver needs enough people they did not give to last time
		stuck = givers_with_previous.keep_if(|giver| List.len(new_recipients(giver)) < needed_per_giver)
		if !stuck.is_empty() {
			return Err(CannotAvoidPrevious(stuck))
		}

		# Those new pairings must fit in the gifts each person receives
		needed = List.len(givers_with_previous) * needed_per_giver
		room = people
			.map(
				|recipient| {
					givers = givers_with_previous.count_if(|giver| new_recipients(giver).contains(recipient))
					givers.min(gifts_each)
				},
			)
			.sum()
		if room < needed {
			return Err(NotEnoughNewPairings(needed, room))
		}
		Ok({})
	}

	## Draw until one is within the repeat limit, or give up
	draw_valid : List(Str), Assignments, Random.State -> Try(Assignments, DrawErr)
	draw_valid = |people, previous, seed| {
		var $seed = seed
		var $attempts_left = max_draws
		while $attempts_left > 0 {
			attempt = draw_once(people, previous, $seed)
			$seed = attempt.state
			match attempt.value {
				Ok(assignments) if within_repeat_limit(previous, assignments) => {
					return Ok(assignments)
				}
				Ok(_) | Err(GaveUp) => {}
				Err(MissingRecipient(giver)) => return Err(MissingRecipient(giver))
			}
			$attempts_left = $attempts_left - 1
		}
		Err(GaveUp)
	}

	## Pair up each gift type in turn, so no one gives the same gift type to the
	## same person as last time or gives two gifts to one person. Earlier gift
	## types can leave no valid pairing for a later one, so this can fail.
	draw_once : List(Str), Assignments, Random.State -> { value : Try(Assignments, [GaveUp, MissingRecipient(Str)]), state : Random.State }
	draw_once = |people, previous, seed| {
		var $seed = seed
		var $drawn = []
		for (_, gift_type) in gift_types {
			last_time = previous.to_list().map(|(giver, gifts)| (giver, gift_type(gifts)))
			attempt = random_pairs(people, last_time.concat($drawn.join()), $seed)
			$seed = attempt.state
			match attempt.value {
				Ok(pairs) => {
					$drawn = $drawn.append(pairs)
				}
				Err(GaveUp) => return { value: Err(GaveUp), state: $seed }
			}
		}

		{ value: assemble(people, $drawn), state: $seed }
	}

	## Turn one list of (giver, recipient) pairs per gift type, in gift_types
	## order, into each giver's gifts
	assemble : List(Str), List(List((Str, Str))) -> Try(Assignments, [MissingRecipient(Str)])
	assemble = |people, drawn| {
		by_type = drawn.map(Dict.from_list)
		recipient_of = |index, giver| {
			pairs = by_type.get(index) ? |_| MissingRecipient(giver)
			pairs.get(giver).map_err(|_| MissingRecipient(giver))
		}
		var $assignments = Dict.empty()
		for giver in people {
			gifts = {
				small1: recipient_of(0, giver)?,
				small2: recipient_of(1, giver)?,
				big: recipient_of(2, giver)?,
				book: recipient_of(3, giver)?,
			}
			$assignments = $assignments.insert(giver, gifts)
		}
		Ok($assignments)
	}

	## Shuffle the people into a cycle, retrying until no pair is excluded
	random_pairs : List(Str), List((Str, Str)), Random.State -> { value : Try(List((Str, Str)), [GaveUp]), state : Random.State }
	random_pairs = |people, excluded, seed| {
		var $seed = seed
		var $attempts_left = max_shuffles
		while $attempts_left > 0 {
			shuffled = Random.step($seed, Random.shuffle(people))
			$seed = shuffled.state
			pairs = make_pairs(shuffled.value)
			if pairs.all(|pair| !excluded.contains(pair)) {
				return { value: Ok(pairs), state: $seed }
			}
			$attempts_left = $attempts_left - 1
		}
		{ value: Err(GaveUp), state: $seed }
	}

	## No one gives to more than `max_repeat_recipients` previous recipients
	within_repeat_limit : Assignments, Assignments -> Bool
	within_repeat_limit = |previous, assignments|
		assignments.to_list().all(
			|(giver, gifts)|
				match previous.get(giver) {
					Ok(previous_gifts) => {
						current = recipients(gifts)
						repeats = recipients(previous_gifts).count_if(|name| current.contains(name))
						repeats <= max_repeat_recipients
					}
					Err(_) => True
				},
		)

	## Invert a draw: for each person, who gives them each gift type
	gift_givers : Assignments -> Try(Assignments, [MissingGiver(Str)])
	gift_givers = |assignments| {
		givers = assignments.to_list()
		giver_of = |recipient, gift_type|
			givers
				.find_first(|(_, gifts)| gift_type(gifts) == recipient)
				.map_ok(|(giver, _)| giver)
				.map_err(|_| MissingGiver(recipient))
		var $inverted = Dict.empty()
		for (person, _) in givers {
			gifts = {
				small1: giver_of(person, |g| g.small1)?,
				small2: giver_of(person, |g| g.small2)?,
				big: giver_of(person, |g| g.big)?,
				book: giver_of(person, |g| g.book)?,
			}
			$inverted = $inverted.insert(person, gifts)
		}
		Ok($inverted)
	}

	## For each of a giver's recipients, who gives that recipient the other gift
	## types, keyed by gift type
	other_givers : Assignments, Gifts(Str) -> Try(Dict(Str, Dict(Str, Str)), [MissingGiver(Str)])
	other_givers = |givers, gifts| {
		var $others = Dict.empty()
		for (gift_type, to_recipient) in gift_types {
			recipient = to_recipient(gifts)
			recipient_givers = givers.get(recipient) ? |_| MissingGiver(recipient)
			by_type = gift_types
				.keep_if(|(other_type, _)| other_type != gift_type)
				.map(|(other_type, to_giver)| (other_type, to_giver(recipient_givers)))
			$others = $others.insert(gift_type, Dict.from_list(by_type))
		}
		Ok($others)
	}

	## Each person receives exactly one of these gifts, and no one else does
	receives_once : List(Str), List(Str) -> Bool
	receives_once = |people, received| received.len() == people.len() and people.all(|person| received.count_if(|name| name == person) == 1)

	## Everyone gives and receives one gift of each type, and gives to four
	## different people, none of them themselves
	is_valid : List(Str), Assignments -> Bool
	is_valid = |people, assignments| {
		givers = assignments.to_list()
		gives_once = gift_types.all(|(_, gift_type)| receives_once(people, givers.map(|(_, gifts)| gift_type(gifts))))
		distinct = givers.all(|(giver, gifts)| gives_properly(giver, gifts))
		assignments.keys() == people and gives_once and distinct
	}

	## No one gives the same gift type to the same person as in the previous
	## draw, or gives to more than `max_repeat_recipients` previous recipients
	respects_previous : Assignments, Assignments -> Bool
	respects_previous = |previous, assignments| {
		no_same_gift = assignments.to_list().all(
			|(giver, gifts)|
				match previous.get(giver) {
					Ok(previous_gifts) => gift_types.all(|(_, gift_type)| gift_type(gifts) != gift_type(previous_gifts))
					Err(_) => True
				},
		)
		no_same_gift and within_repeat_limit(previous, assignments)
	}
}

test_people : List(Str)
test_people = ["1", "2", "3", "4", "5", "6", "7", "8"]

# 5 people give to all 4 others, so the same people cannot avoid repeating
expect {
	five = ["1", "2", "3", "4", "5"]
	match Draw.draw(five, Dict.empty(), 0) {
		Ok(previous) => Draw.draw(five, previous, 1) == Err(CannotAvoidPrevious(five))
		Err(_) => False
	}
}

# 6 previous givers each need the one newcomer, who receives only 4 gifts
expect {
	six = ["1", "2", "3", "4", "5", "6"]
	match Draw.draw(six, Dict.empty(), 0) {
		Ok(previous) => Draw.draw(six.append("7"), previous, 1) == Err(NotEnoughNewPairings(12, 10))
		Err(_) => False
	}
}

# make_pairs closes the cycle
expect Draw.make_pairs([1, 2, 3]) == [(1, 2), (2, 3), (3, 1)]
expect Draw.make_pairs([]) == []

# The seed decides the draw
expect {
	first = Draw.draw(test_people, Dict.empty(), 42)
	first == Draw.draw(test_people, Dict.empty(), 42) and first != Draw.draw(test_people, Dict.empty(), 123)
}

# Draws follow the gift rules across seeds
expect List.from_iter((0.U32).until(20)).all(
	|seed|
		match Draw.draw(test_people, Dict.empty(), seed) {
			Ok(assignments) => Draw.is_valid(test_people, assignments)
			Err(_) => False
		},
)

# Bad inputs are rejected before drawing
expect Draw.draw(["1", "2", "3", "4"], Dict.empty(), 0) == Err(TooFewPeople(4))
expect Draw.draw(["1", "2", "3", "4", "1"], Dict.empty(), 0) == Err(DuplicateNames(["1"]))
expect Draw.draw(["1", "2", "3", "2", "1", "1"], Dict.empty(), 0) == Err(DuplicateNames(["2", "1"]))

# Names that differ only by case are one person, and blank or padded names are refused
expect Draw.draw(["Eve", "Ann", "BOB", "Cal", "Bob"], Dict.empty(), 0) == Err(DuplicateNames(["BOB", "Bob"]))
expect Draw.draw(["Eve", "Ann", "BOB", "  ", "Bob "], Dict.empty(), 0) == Err(InvalidNames(["  ", "Bob "]))

# Someone who left is ignored, whether they gave or received last time
expect {
	previous = Dict.from_list([("9", { small1: "1", small2: "2", big: "3", book: "4" }), ("1", { small1: "2", small2: "3", big: "4", book: "9" })])
	match Draw.draw(test_people, previous, 0) {
		Ok(next) => Draw.is_valid(test_people, next) and Draw.respects_previous(previous, next) and Draw.departed(test_people, previous) == ["9"]
		Err(_) => Bool.False
	}
}

# A previous draw where someone gave to themselves, or gave one person two gifts, is refused
expect {
	previous = Dict.from_list([("1", { small1: "1", small2: "1", big: "1", book: "1" }), ("2", { small1: "3", small2: "3", big: "4", book: "5" }), ("3", { small1: "1", small2: "2", big: "4", book: "5" })])
	Draw.draw(test_people, previous, 0) == Err(InvalidPrevious(["1", "2"]))
}

# A follow-up draw with a newcomer respects the previous one
expect {
	more_people = test_people.append("9")
	match Draw.draw(test_people, Dict.empty(), 0) {
		Ok(previous) =>
			List.from_iter((1.U32).to(5)).all(
				|seed|
					match Draw.draw(more_people, previous, seed) {
						Ok(assignments) => Draw.is_valid(more_people, assignments) and Draw.respects_previous(previous, assignments)
						Err(_) => False
					},
			)
		Err(_) => False
	}
}

# gift_givers inverts each gift type
expect {
	inverts = |seed| {
		assignments = Draw.draw(test_people, Dict.empty(), seed)?
		givers = Draw.gift_givers(assignments)?
		Ok(
			assignments.to_list().all(
				|(giver, gifts)|
					Draw.gift_types.all(|(_, gift_type)| givers.get(gift_type(gifts)).map_ok(gift_type) == Ok(giver)),
			),
		)
	}
	inverts(7) == Ok(True)
}

# other_givers lists the three other people giving to each recipient
expect {
	lists_others = |seed| {
		assignments = Draw.draw(test_people, Dict.empty(), seed)?
		givers = Draw.gift_givers(assignments)?
		var $all_ok = True
		for (giver, gifts) in assignments.to_list() {
			others = Draw.other_givers(givers, gifts)?
			for (gift_type, to_recipient) in Draw.gift_types {
				recipient = to_recipient(gifts)
				by_type = others.get(gift_type)?
				gives_to_recipient = |other_giver| assignments.get(other_giver).map_ok(|g| Draw.recipients(g).contains(recipient)) == Ok(True)
				$all_ok = $all_ok
					and by_type.len() == 3
					and !by_type.contains(gift_type)
					and by_type.to_list().all(|(_, other_giver)| other_giver != giver and gives_to_recipient(other_giver))
			}
		}
		Ok($all_ok)
	}
	lists_others(7) == Ok(True)
}

# A name whose capitals changed since last year is the same person, not someone who left
expect {
	five = ["Ann", "Bob", "Cal", "Dee", "Eve"]
	lower = five.map(|name| name.with_ascii_lowercased())
	match Draw.draw(lower, Dict.empty(), 0) {
		Ok(previous) => Draw.draw(five, previous, 1) == Err(CannotAvoidPrevious(five)) and Draw.departed(five, previous).is_empty()
		Err(_) => Bool.False
	}
}
