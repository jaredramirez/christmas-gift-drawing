# Christmas Secret Santa Generator

Development requires [Nix](https://nixos.org/download/) and
[devenv 2.x](https://devenv.sh/getting-started/). The environment pins
Roc 0.1.0 and devenv modules v2.1.2; `devenv.lock` pins the Nix inputs.
The app uses the [basic-cli](https://github.com/roc-lang/basic-cli) platform,
[roc-random](https://github.com/kili-ilo/roc-random), and
[roc-base64](https://github.com/niclas-ahden/roc-base64), which Roc downloads
on first use.

```sh
devenv shell
just check
just test
```

With direnv installed, `direnv allow` activates the same environment automatically.

CI runs `just check`, `just test` and `just verify-quick` on every pull request
and push to main, and the full `just verify 60` every night, with the Roc
release and checksum from `devenv.nix`. `verify-quick` skips the three slowest
model searches and fuzzes each target for three seconds; about 90 seconds of
either run is compiling roc-star's solver and model checker.

Create `people.json` with an ordered list of people (names must be unique):

```json
[{"name":"Alice"},{"name":"Bob"},{"name":"Carol"},{"name":"Dave"},{"name":"Eve"},{"name":"Frank"},{"name":"Grace"},{"name":"Heidi"}]
```

Run a random draw, or supply a seed from 0 to 4294967295 to reproduce one:

```sh
just run
just run --seed 42
```

The same seed, people in the same order, previous draw, and dependency versions
produce the same assignments and output links. Omitting `--seed` uses fresh
randomness. Run with `--help` for usage. The program prints a link for each
person, in `people.json` order; it does not send them.

Each person gives and receives one gift in each of four categories, with four
different recipients and no self assignments. At least five people are required.
Each link also lists, for each of that person's recipients, who gives the
recipient the other three gifts.

Pass `--previous FILE` to avoid repeating a past draw. The file maps each giver
to their recipients:

```json
{"Alice":{"small1":"Bob","small2":"Carol","big":"Dave","book":"Eve"}}
```

No one gives the same gift type to the same person as before, or gives to more
than two of their previous recipients. People in the previous draw who are not
in `people.json` are ignored, with a warning. Some previous draws leave no room
for a new one, such as the same five or six people again; the app checks
counting bounds first and explains why instead of searching forever. Past draws are
recorded in `past-gens/`.

## Layout

- `src/main.roc`: the command line app
- `src/Draw.roc`: the draw, as pure functions of the people, previous draw, and seed
- `src/Args.roc`: command line parsing
- Base64 for the links comes from [niclas-ahden/roc-base64](https://github.com/niclas-ahden/roc-base64);
  links use its URL-safe, unpadded `encode_url`
- `src/follow-up.roc`: texts everyone a new link with `other_givers` over iMessage,
  rebuilt from `past-gens/2026.txt`. `just follow-up prepare` writes the messages,
  `just follow-up contacts` saves phone numbers to `phones.json`, and
  `just follow-up send` lists who would get a text (`--send` to send).
- `src/quality.roc`: a [roc-star](https://lukewilliamboswell.github.io/roc-star/)
  suite that checks the draw rules. `just verify` runs every target once and
  writes its evidence to `.roc-star/results.sqlite`; `just fuzz draw 30`
  explores one fuzz target for 30 seconds. The shipped app does not depend on
  roc-star. The other modules in `src/` are its checks.
- `roc-bugs/`: small reproductions of problems found in Roc and its libraries

## What the quality suite checks

`just verify` runs every check below once, in about six minutes. Exhaustive
searches cover every case in a small world; fuzz targets sample larger ones
and keep the inputs that found bugs as examples.

| Check | How | Covers |
| --- | --- | --- |
| Base64 loses nothing | Solve proofs; the 3-byte one is paired with the library's compiled encoder, and a round-trip fuzz target checks the library against an independent decoder | Every 1, 2 and 3 byte chunk |
| `is_valid` accepts exactly the draws that follow the rules | Model search against `Exact` | Every draw of 5 people, and every input to its two parts |
| The counting bounds never refuse a possible draw | Model search, `Exact` decides | Every previous draw of 5 people, followed by the same 5 or one more |
| The draw never gives up when a draw exists | Model search and fuzzing | Every previous draw of 5 people followed by 8, and joins and departures from 5 to 8 |
| Year over year, every draw follows the rules or is refused with a reason | Model search | Every history of 5 draws, joins and departures from 7 people |
| Each link names the right other givers | Model search | Every draw of 5 people |

`src/Exact.roc` is the reference: a plain backtracking search that shares no
code with the draw. It finds 1,344 draws of 5 people and 1,128,960 of 6,
the counts OEIS A000479 gives for Latin squares with a constant diagonal.

Searches of 6 people or more are fuzzed rather than exhausted, so a pass
there is evidence, not proof. Proving that no draw exists for 7 people takes
`Exact` seconds per case, so the 7-person refusals rest on the counting
argument in `Draw.check_previous`. The draw only makes draws where each gift
type is one cycle through everyone, so it can never make some draws that
`is_valid` and `Exact` accept, and nothing checks that the draws it can make
are equally likely.
