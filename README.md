# Infector

Find changes to Haskell code that your Cabal tests miss.

## Installation

```sh
# From the Infector checkout on Linux or macOS, activate the pinned tools.
mise trust
mise install
eval "$(mise env -s bash)"

# Use GHC 9.14.2 with cabal-install 3.18.2.0, or GHC 9.14.1 with cabal-install 3.16.1.0.
# With GHC 9.14.1 in a checkout, add --project-file=cabal.project.ghc-9.14.1 to the install command.
infector_bin="${INFECTOR_BIN:-$HOME/.local/bin}"
mkdir -p "$infector_bin"
cabal install infector:exe:infector --installdir="$infector_bin" --install-method=copy
export PATH="$infector_bin:$PATH"
```

## Usage

```sh
# Run infector run at the root of your Cabal project, or try the example below.
sample=$(mktemp -d)
fixture=fixtures/e2e/eligibility
[ -d "$fixture" ] || fixture="infector/$fixture"
cp -R "$fixture" "$sample/eligibility"
cd "$sample/eligibility"

# The suite checks ages 17 and 19 and misses the change at age 18, so the command exits with status 1.
infector run
# src/Eligibility.hs:4:31  survived 3675ea67442a428a
# - eligible age minimumAge = age >= minimumAge
# + eligible age minimumAge = age > minimumAge
# Reached by: eligibility:test:ages

# The same suite detects the change from >= to < at the same location.
infector run --mutant 45ce868d8289a320
# Killed by: eligibility:test:ages

# Both operands are variables, so the GHCi example demonstrates the operator.
ghc -ignore-dot-ghci -e '((18 :: Int) >= 18, (18 :: Int) > 18)'
# (True,False)

# Add the missing assertion to the sample and replay the survivor.
sed 's/eligible 19 18/and [eligible 18 18, eligible 19 18]/' test/Main.hs > "$sample/Main.hs"
mv "$sample/Main.hs" test/Main.hs
infector run --mutant 3675ea67442a428a --report json=report.json
# Killed by: eligibility:test:ages
```

## Documentation

[Read the documentation](docs/README.md).

## License

Licensed under the [Apache License, Version 2.0](LICENSE-APACHE) or the [Massachusetts Institute of Technology (MIT) license](LICENSE-MIT), at your option.

Contributions use both licenses unless you state other terms.
