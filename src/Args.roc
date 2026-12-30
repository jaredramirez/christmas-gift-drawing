## Command line parsing, kept pure so the quality suite can check it
Args := [].{

	## The command line options
	Options : { seed : [Fixed(U32), Fresh], previous : [File(Str), NoPrevious], help : Bool }

	## Parse the arguments after the program name. Each option may be given once.
	parse : List(Str) -> Try(Options, [BadArgs(Str)])
	parse = |args| parse_from(args, { seed: Fresh, previous: NoPrevious, help: False })

	parse_from : List(Str), Options -> Try(Options, [BadArgs(Str)])
	parse_from = |args, parsed|
		match args {
			[] => Ok(parsed)
			["--help", .. as rest] => parse_from(rest, { ..parsed, help: True })
			["--seed", value, .. as rest] =>
				match (parsed.seed, U32.from_str(value)) {
					(Fixed(_), _) => Err(BadArgs("--seed was given more than once"))
					(Fresh, Ok(seed)) => parse_from(rest, { ..parsed, seed: Fixed(seed) })
					(Fresh, Err(_)) => Err(BadArgs("--seed must be an integer from 0 to 4294967295, but got ${value}"))
				}
			["--previous", path, .. as rest] =>
				match parsed.previous {
					File(_) => Err(BadArgs("--previous was given more than once"))
					NoPrevious => parse_from(rest, { ..parsed, previous: File(path) })
				}
			[other, ..] => Err(BadArgs("Unknown or incomplete argument: ${other}"))
		}
}

expect Args.parse([]) == Ok({ seed: Fresh, previous: NoPrevious, help: False })
expect Args.parse(["--seed", "42", "--previous", "last.json"]) == Ok({ seed: Fixed(42), previous: File("last.json"), help: False })
expect Args.parse(["--seed", "1", "--seed", "2"]) == Err(BadArgs("--seed was given more than once"))
expect Args.parse(["--previous", "7", "--help", "--previous", "--seed"]) == Err(BadArgs("--previous was given more than once"))
