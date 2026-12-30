## An exact reference for the draw: a plain backtracking search that shares
## no code with `Draw` and either finds every draw that follows the rules or
## proves there is none.
##
## A draw fills one slot per giver and gift type, gift types in order, givers
## in order. A recipient fits a slot when it is not the giver, has not
## received this gift type yet, is not one of the giver's other recipients,
## did not get this gift type from this giver last time, and does not make
## the giver give to more than two of last time's recipients.
Exact := [].{

	## Gift types in the order `Draw.Gifts` lists them
	gift_count : U64
	gift_count = 4

	## Last time's recipients by gift type for one giver, or none
	Last : List(Str)

	## A partial draw: `chosen` holds recipients slot by slot, gift type major
	Partial : { chosen : List(Str) }

	## The giver and gift type of a slot
	slot_of : List(Str), U64 -> { giver : Str, gift : U64 }
	slot_of = |people, slot| {
		count = people.len()
		{ giver: people.get(slot % count) ?? "", gift: slot // count }
	}

	## The recipients the giver has been given in the slots so far
	given_by : List(Str), List(Str), Str -> List(Str)
	given_by = |people, chosen, giver| {
		count = people.len()
		var $names = []
		var $slot = 0
		for name in chosen {
			if people.get($slot % count) == Ok(giver) {
				$names = $names.append(name)
			}
			$slot = $slot + 1
		}
		$names
	}

	## Who may fill the next slot of a partial draw
	candidates : List(Str), Dict(Str, Last), List(Str) -> List(Str)
	candidates = |people, last, chosen| {
		count = people.len()
		slot = chosen.len()
		if slot >= count * gift_count {
			return []
		}
		{ giver, gift } = slot_of(people, slot)
		this_gift = chosen.drop_first(gift * count)
		already = given_by(people, chosen, giver)
		last_time = last.get(giver) ?? []
		people.keep_if(
			|name| {
				repeats = already.append(name).count_if(|other| last_time.contains(other))
				name != giver
					and !this_gift.contains(name)
					and !already.contains(name)
					and last_time.get(gift) != Ok(name)
					and repeats <= 2
			},
		)
	}

	## Every complete draw, as recipients slot by slot
	all : List(Str), Dict(Str, Last) -> List(List(Str))
	all = |people, last| {
		var $done = []
		var $stack = [[]]
		while !$stack.is_empty() {
			chosen = $stack.last() ?? []
			$stack = $stack.drop_last(1)
			if chosen.len() == people.len() * gift_count {
				$done = $done.append(chosen)
			} else {
				for name in candidates(people, last, chosen) {
					$stack = $stack.append(chosen.append(name))
				}
			}
		}
		$done
	}

	## Who may fill `slot` when the other slots hold `filled`, where an empty
	## name marks an empty slot. The same rules as `candidates`, for any order.
	fits : List(Str), Dict(Str, Last), List(Str), U64 -> List(Str)
	fits = |people, last, filled, slot| {
		count = people.len()
		{ giver, gift } = slot_of(people, slot)
		giver_index = slot % count
		this_gift = filled.drop_first(gift * count).take_first(count)
		already = List.from_iter((0.U64).until(gift_count)).keep_oks(|g| filled.get(g * count + giver_index)).keep_if(|name| name != "")
		last_time = last.get(giver) ?? []
		people.keep_if(
			|name| {
				repeats = already.append(name).count_if(|other| last_time.contains(other))
				name != giver
					and !this_gift.contains(name)
					and !already.contains(name)
					and last_time.get(gift) != Ok(name)
					and repeats <= 2
			},
		)
	}

	## Some complete draw, or none. Fills the empty slot with the fewest
	## choices first, and backs out of a partial draw as soon as any empty
	## slot has none, which keeps proving that there is no draw fast.
	find : List(Str), Dict(Str, Last) -> Try(List(Str), [NoDraw])
	find = |people, last| {
		total = people.len() * gift_count
		var $stack = [List.repeat("", total)]
		while !$stack.is_empty() {
			filled = $stack.last() ?? []
			$stack = $stack.drop_last(1)
			var $best = Err(Complete)
			var $dead = Bool.False
			for slot in List.from_iter((0.U64).until(total)) {
				if !$dead and filled.get(slot) == Ok("") {
					choices = fits(people, last, filled, slot)
					if choices.is_empty() {
						$dead = Bool.True
					}
					match $best {
						Ok((_, fewest)) if fewest.len() <= choices.len() => {}
						_ => {
							$best = Ok((slot, choices))
						}
					}
				}
			}
			if !$dead {
				match $best {
					Err(Complete) => return Ok(filled)
					Ok((slot, choices)) =>
						for name in choices {
							$stack = $stack.append(filled.set(slot, name) ?? filled)
						}
				}
			}
		}
		Err(NoDraw)
	}
}

# A draw of five people is a 5 by 5 Latin square whose diagonal is the one
# symbol "gives to self", and OEIS A000479 counts 1,344 of those
expect Exact.all(["a", "b", "c", "d", "e"], Dict.empty()).len() == 1344

# find agrees with all on whether five people have a draw, with and without a previous one
expect {
	five = ["a", "b", "c", "d", "e"]
	first = Exact.all(five, Dict.empty()).first() ?? []
	last = Dict.from_list(five.map_with_index(|giver, i| (giver, [0, 1, 2, 3].map(|g| first.get(g * 5 + i) ?? ""))))
	Exact.find(five, Dict.empty()).is_ok() and Exact.find(five, last) == Err(NoDraw) and Exact.all(five, last).is_empty()
}
