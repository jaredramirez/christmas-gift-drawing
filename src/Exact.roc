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

	## Some complete draw, or none
	find : List(Str), Dict(Str, Last) -> Try(List(Str), [NoDraw])
	find = |people, last| {
		var $stack = [[]]
		while !$stack.is_empty() {
			chosen = $stack.last() ?? []
			$stack = $stack.drop_last(1)
			if chosen.len() == people.len() * gift_count {
				return Ok(chosen)
			}
			for name in candidates(people, last, chosen) {
				$stack = $stack.append(chosen.append(name))
			}
		}
		Err(NoDraw)
	}
}

# A draw of five people is a 5 by 5 Latin square whose diagonal is the one
# symbol "gives to self", and OEIS A000479 counts 1,344 of those
expect Exact.all(["a", "b", "c", "d", "e"], Dict.empty()).len() == 1344
