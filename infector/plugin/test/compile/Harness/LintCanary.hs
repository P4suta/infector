{- | The Core Lint canary: a plugin that makes ill-typed Core on purpose, so that a session shows whether the harness's Core Lint runs.
In the type-checked bindings of every module, it puts the class method @/@ of @Fractional@ in place of each occurrence of the class method @+@ of @Num@.
Each occurrence keeps its wrapper with its type arguments and its @Num@ dictionary, so @/@ receives a dictionary of the wrong class.
The type checker's view of the occurrence's type stays the same, and Core Lint rejects the dictionary right after the desugarer.
The plugin validates nothing, writes no manifest, takes no options, and needs the @ghc@ library alone.
-}
module Harness.LintCanary (lintCanary) where

import Data.Data (Data, cast, gmapT)
import Data.Maybe (fromMaybe)
import GHC.Builtin.Names (gHC_INTERNAL_NUM, gHC_INTERNAL_REAL)
import GHC.Driver.Plugins (Plugin (typeCheckResultAction), defaultPlugin)
import GHC.Hs (GhcTc, HsExpr (HsVar))
import GHC.Iface.Env (lookupOrig)
import GHC.Tc.Types (TcGblEnv (tcg_binds), TcM)
import GHC.Tc.Utils.Env (tcLookupId)
import GHC.Types.Name (Name)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.SrcLoc (GenLocated (L))
import GHC.Types.Var (Id, varName)

-- | The canary plugin.
lintCanary :: Plugin
lintCanary = defaultPlugin{typeCheckResultAction = \_ _ env -> divideInstead env}

-- | The module's bindings with @/@ in place of every use of @+@, each inside the wrapper that the type checker gave the use of @+@.
divideInstead :: TcGblEnv -> TcM TcGblEnv
divideInstead env = do
    plus <- lookupOrig gHC_INTERNAL_NUM (mkVarOcc "+")
    divide <- tcLookupId =<< lookupOrig gHC_INTERNAL_REAL (mkVarOcc "/")
    pure env{tcg_binds = everywhere (dividing plus divide) (tcg_binds env)}

-- | The node with @/@ in place of an identifier that names @+@, and any other node unchanged.
dividing :: (Data node) => Name -> Id -> node -> node
dividing plus divide node = fromMaybe node (cast . replaced =<< cast node)
  where
    replaced :: HsExpr GhcTc -> HsExpr GhcTc
    replaced expression = case expression of
        HsVar extension (L location identifier) | varName identifier == plus -> HsVar extension (L location divide)
        _ -> expression

-- | Applies the function to every node of the value, the children of a node before the node.
everywhere :: (Data value) => (forall node. (Data node) => node -> node) -> value -> value
everywhere change = change . gmapT (everywhere change)
