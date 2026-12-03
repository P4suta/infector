# Infector

Find changes to Haskell code that your Cabal tests miss.

## Installation

```sh
# From the Infector checkout on Linux or macOS, install the pinned toolchain.
mise trust
mise install
infector_bin="${INFECTOR_BIN:-$HOME/.local/bin}"
mkdir -p "$infector_bin"
mise x -- cabal install infector:exe:infector --installdir="$infector_bin" --install-method=copy
export PATH="$infector_bin:$PATH"
```

## Usage

```sh
# Put GHC 9.14.1 and cabal-install 3.16.1.0 on PATH before leaving the checkout.
eval "$(mise env -s bash)"
sample=$(mktemp -d)
cp -R infector/fixtures/e2e/eligibility "$sample/eligibility"
cd "$sample/eligibility"

# The suite checks ages 17 and 19 with a minimum age of 18.
infector run
# src/Eligibility.hs:4:31  survived 3675ea67442a428a
# - eligible age minimumAge = age >= minimumAge
# + eligible age minimumAge = age > minimumAge
# Reached by: eligibility:test:ages

# Add eligible 18 18 to the conjunction in test/Main.hs and rerun the same mutation.
infector run --mutant 3675ea67442a428a
# src/Eligibility.hs:4:31  killed 3675ea67442a428a
```

## License

Licensed under the [Apache License, Version 2.0](LICENSE-APACHE) or the [Massachusetts Institute of Technology (MIT) license](LICENSE-MIT), at your option.

Contributions use both licenses unless you state other terms.
