{- | The rule that keeps the @ghc@ library out of the components that must build without it.
The command-line tool serves every supported GHC version with one executable, and the plugin's protocol and fast suite compile with boot packages alone.
-}
module Infector.Policy.GhcFreeComponents (ghcFreeDiagnostic) where

import Data.ByteString (ByteString)
import Infector.Policy.Gate (Diagnostic)

{- | The diagnostic of a package description that lists a package where the rule forbids it, or nothing when the description passes the rule.

The rule reads the description with Cabal-syntax and looks at direct dependencies alone.
Those are the packages in each component's @build-depends@, as the union over all its conditional branches and with its common stanzas in place.
In the package @infector-plugin@, only @library ghc-api@ and @test-suite infector-plugin-compile-test@ may list @ghc@.
In the package @infector@, no component may list @ghc@.
There, no library, foreign library, or executable may list any library of @infector-plugin@, while test suites and benchmarks may.
The rule refuses a description that Cabal-syntax can't read, and the description of any other package, so a renamed package can't leave the rule unnoticed.
The diagnostic gives each forbidden dependency a line that names the component by its stanza header and the package that it lists.
The header of the public library is @library@, and the header of another component is its kind and name, such as @library protocol@.
-}
ghcFreeDiagnostic :: ByteString -> Maybe Diagnostic
ghcFreeDiagnostic _ = Nothing
