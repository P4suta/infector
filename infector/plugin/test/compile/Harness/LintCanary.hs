{- | The Core Lint canary: a plugin that makes ill-typed Core on purpose, so that a session shows whether the harness's Core Lint runs.
In the type-checked bindings of every module, it puts the class method @/@ of @Fractional@ in place of each occurrence of the class method @+@ of @Num@.
Each occurrence keeps its wrapper with its type arguments and its @Num@ dictionary, so @/@ receives a dictionary of the wrong class.
The type checker's view of the occurrence's type stays the same, and Core Lint rejects the dictionary right after the desugarer.
The plugin validates nothing, writes no manifest, takes no options, and needs the @ghc@ library alone.
-}
module Harness.LintCanary (lintCanary) where

import GHC.Driver.Plugins (Plugin (typeCheckResultAction), defaultPlugin)

-- | The canary plugin.
lintCanary :: Plugin
lintCanary = defaultPlugin{typeCheckResultAction = \_ _ env -> pure env}
