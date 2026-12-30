set positional-arguments

# List available commands.
default:
    @just --list

check:
    roc check src/main.roc
    roc check src/quality.roc
    roc check src/follow-up.roc

test:
    roc test src/main.roc
    roc test src/follow-up.roc
    roc test src/quality.roc

run *args:
    roc src/main.roc "$@"

# Send the follow-up texts: prepare, contacts, then send. See --help.
follow-up *args:
    roc src/follow-up.roc "$@"

build:
    roc build src/main.roc --output=main

fmt:
    roc fmt src

# Run the roc-star suite once: every example, proof and model search, plus
# a short exploration of each fuzz target. Evidence goes to .roc-star/results.sqlite.
verify seconds="10":
    mkdir -p .roc-star
    roc build --fuzz src/quality.roc --output=.roc-star/quality
    cd .roc-star && rm -f results.sqlite && ./quality suite --only=solve,model,fuzz --time={{seconds}} --db=results.sqlite

# The quick suite for pull requests: every proof, the small model searches,
# and each fuzz target's examples plus three seconds of exploration. It skips the
# refusals, no-give-up and years searches, which take about three minutes.
verify-quick:
    mkdir -p .roc-star/quick
    roc build --fuzz src/quality.roc --output=.roc-star/quality
    cd .roc-star/quick && rm -f *.sqlite && ../quality suite --only=solve,fuzz --time=3 --db=solve-and-fuzz.sqlite
    cd .roc-star/quick && for t in checker-accepts-valid-draws checker-receives-once checker-gives-properly links-name-other-givers; do ../quality suite --only=model --target=$t --db=$t.sqlite || exit 1; done

# Explore one fuzz target for the given number of seconds, keeping its corpus.
fuzz target="draw" seconds="30":
    mkdir -p .roc-star
    roc build --fuzz src/quality.roc --output=.roc-star/quality
    cd .roc-star && ./quality run --target={{target}} --time={{seconds}}
