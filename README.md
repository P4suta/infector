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
# From the Infector checkout, fetch pinned Parsec and containers sources with the authenticated GitHub CLI.
mise run test:upstream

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

# The same suite detects the change from >= to < at the same location.
infector run --mutant 45ce868d8289a320
# Killed by: eligibility:test:ages

# Both operands are variables, so Infector labels the GHCi example as a generic operator example.
ghc -ignore-dot-ghci -e '((18 :: Int) >= 18, (18 :: Int) > 18)'
# (True,False)

# Add eligible 18 18 to the conjunction in test/Main.hs and replay the same mutant.
infector run --mutant 3675ea67442a428a --report json=report.json
# Killed by: eligibility:test:ages

# For a failing QuickCheck property, read the counterexample from the reported output before starting another campaign.
# Each mutant's runs object in report.json gives the verdict of each suite that ran it.

# At the root of haskell/containers at 953428ad, run all suites against the selected library.
# set-properties detects the changed rank in lookupIndex.
# infector run --mutate-package containers --mutant e5d9e7a1ce0d0fb8

# intset-properties detects the change in isProperSubsetOf on two empty sets.
# infector run --mutate-package containers --mutant c00e12371d7dc3e6

# seq-properties detects a lost element when chunksOf splits a singleton sequence into chunks of size 2.
# infector run --mutate-package containers --mutant d361c8b7cdfaabf2

# Changing the unsigned bound in splitAt splits [1,2] at index 2 into [1] and [2].
# infector run --mutate-package containers --mutant acaa852ddd1fcc3f

# Changing takeWhile to dropWhile in Data.Tree.levels makes tree-properties time out.
# infector run --mutate-package containers --mutant e36e5d1645d2d0a1

# Reading up to four levels gives [[1],[2,3],[4]] in the original and [[],[],[],[]] in the mutant.
# ghc -ignore-dot-ghci -e 'import Data.Tree' -e 'take 4 (levels (Node (1 :: Int) [Node 2 [], Node 3 [Node 4 []]]))'

# Changing the second term of the bit queue's display range removes its high word.
# infector run --mutate-package containers --mutant 1d4ccec3b765d736

# The public prop_bcc property detects a change from min to max in Data.Graph.bcc.
# The triangle test supplies the edges [(1,2),(2,1),(2,3),(3,2),(3,1),(1,3)].
# Its sorted components change from [[1,2,3]] to [[1,3],[2,3]].
# TASTY_QUICKCHECK_REPLAY=42 infector run --mutate-package containers --mutant 702af28e0fcdce24

# No public suite reaches the addition in Data.Graph.indegree.
# infector run --mutate-package containers --mutant 26ee2fcdf952ff6d

# Infector checks incoming edge counts [0,2,1,0] for edges [(0,1),(0,1),(1,2)] on vertices 0 through 3.
# graph-properties still finds the right vertex after changing the binary search midpoint.
# infector run --mutate-package containers --mutant 42e88709453bf3ac

# Looking up the last of 1,023 keys takes 10 comparisons with div and 512 with mod.

# At the root of haskell/parsec at 6845fdd1, replay each change separately.
# infector run --mutant 0af8b3a0b1adbef2  # No public suite reaches the character literal boundary.
# infector run --mutant 9a3c62599530446c  # Quoted U+001A survives the public suites.
# infector run --mutant 98f8c20725cac426  # Bug35 detects the subtraction in the numeric parser.
# infector run --mutant 1c1c3c6d89fc01e7  # No public suite reaches the equality method for ParseError.
# infector run --mutant 9c4242eb3f987805  # Compare the error positions with /=.
# infector run --mutant 8cb7ef2505a2c3aa  # Compare the error messages with /=.
# Infector's equality test detects all three changes using errors with matching and differing positions and messages.
# infector run --mutant 5aae69bc199c75b6  # No public suite reaches the tab stop calculation.
# After one letter and a tab, sourceColumn returns 9 with mod and 10 with div.
# infector run --mutant 08849344d88d0305  # Make javaStyle match reserved words case-sensitively.
# infector run --mutant f5101a1b8246d83e  # Make emptyDef match reserved words case-insensitively.
# The public suites reach neither setting.
# Infector checks how each parser handles "class", "CLASS", and "className".
```

## License

Licensed under the [Apache License, Version 2.0](LICENSE-APACHE) or the [Massachusetts Institute of Technology (MIT) license](LICENSE-MIT), at your option.

Contributions use both licenses unless you state other terms.
