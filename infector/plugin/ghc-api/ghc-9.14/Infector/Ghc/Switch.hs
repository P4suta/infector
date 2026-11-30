{- | Everything that the plugin adds to a module: the switch at each mutated use, a guard for each mutant, and the module's one probe.
The added code refers only to entities of the package @ghc-internal@, so a module needs no new dependency.
-}
module Infector.Ghc.Switch (
    switchOccurrence,
    newGuard,
    guardBindings,
) where

import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Data.Text qualified as Text
import GHC.Builtin.Names (ioTyConName)
import GHC.Builtin.Types (boolTy, falseDataConId, justDataCon, manyDataConTy, maybeTyCon, nothingDataCon, stringTy)
import GHC.Core (Alt (Alt), AltCon (DataAlt), CoreExpr, Expr (Type, Var))
import GHC.Core.Make (mkCoreApps, mkCoreLams, mkStringExpr, mkWildCase)
import GHC.Core.Seq (seqExpr)
import GHC.Core.Type (mkTyConApp, mkVisFunTyMany, unrestricted)
import GHC.Data.Bag (unitBag)
import GHC.Data.FastString (fsLit)
import GHC.Hs (GhcTc, HsBindLR (VarBind), HsExpr (HsIf, HsPar, HsVar, XExpr), LHsBind, LHsExpr, XXExprGhcTc (WrapExpr))
import GHC.Iface.Env (lookupOrig, newGlobalBinder)
import GHC.Parser.Annotation (HasAnnotation, noAnnSrcSpan)
import GHC.Tc.Types (TcM)
import GHC.Tc.Types.Evidence (EvTerm (EvExpr), HsWrapper (WpLet), TcEvBinds (EvBinds), mkGivenEvBind)
import GHC.Tc.Utils.Env (tcLookupId, tcLookupTyCon)
import GHC.Tc.Utils.Monad (newSysLocalId)
import GHC.Types.Basic (neverInlinePragma)
import GHC.Types.Id (idType, mkLocalId, setInlinePragma)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.SrcLoc (GenLocated (L), generatedSrcSpan, getLoc)
import GHC.Types.Var (Id)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule)
import Infector.Ghc.Ast (Occurrence (occurrenceNode, occurrenceWrappers))
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)
import Language.Haskell.Syntax.Extension (noExtField)
import Language.Haskell.Syntax.Module.Name (mkModuleName)

{- | The switch that replaces a use at its own location: the use of the replacement when the guard holds, and the original use otherwise.
The use of the replacement keeps the original use's wrappers of type and dictionary arguments.
Every node below the outer parenthesis has a generated span, so the original use sits below a parenthesis of its own.
-}
switchOccurrence :: Id -> Id -> Occurrence -> LHsExpr GhcTc
switchOccurrence guard replacement occurrence =
    L (getLoc original) (HsPar noExtField (generated (HsIf noExtField (generated (HsVar noExtField (generated guard))) (generated mutant) (generated (HsPar noExtField original)))))
  where
    original :: LHsExpr GhcTc
    original = occurrenceNode occurrence

    mutant :: HsExpr GhcTc
    mutant = foldl' (\inner wrapper -> XExpr (WrapExpr wrapper inner)) (HsVar noExtField (generated replacement)) (reverse (occurrenceWrappers occurrence))

-- | A new top-level binder of type @Bool@ that GHC never inlines, named after the mutant's id.
newGuard :: Module -> MutantId -> TcM Id
newGuard owner mutant = do
    name <- newGlobalBinder owner (mkVarOcc ("$infector_g_" <> Text.unpack (renderMutantId mutant))) generatedSrcSpan
    pure $! mkLocalId name manyDataConTy boolTy `setInlinePragma` neverInlinePragma

{- | The top-level bindings of the module's probe and of each guard, which applies the probe to its mutant's id.
The probe of an id gives @True@ exactly when @INFECTOR_ACTIVE@ holds that id.
It evaluates the Core of every binding before it returns the bindings.
-}
guardBindings :: Module -> [(MutantId, Id)] -> TcM [LHsBind GhcTc]
guardBindings owner guards = do
    lookupEnv <- internal "GHC.Internal.System.Environment" "lookupEnv"
    unsafePerformIO <- internal "GHC.Internal.IO.Unsafe" "unsafePerformIO"
    bindIO <- internal "GHC.Internal.Base" "bindIO"
    returnIO <- internal "GHC.Internal.Base" "returnIO"
    eqString <- internal "GHC.Internal.Base" "eqString"
    io <- tcLookupTyCon ioTyConName
    probeName <- newGlobalBinder owner (mkVarOcc "$infector_probe") generatedSrcSpan
    let probe = mkLocalId probeName manyDataConTy (mkVisFunTyMany stringTy (mkTyConApp io [boolTy]))
        maybeString = mkTyConApp maybeTyCon [stringTy]
    mutant <- newSysLocalId (fsLit "mutant") manyDataConTy stringTy
    active <- newSysLocalId (fsLit "active") manyDataConTy maybeString
    value <- newSysLocalId (fsLit "value") manyDataConTy stringTy
    variable <- mkStringExpr "INFECTOR_ACTIVE"
    let matched =
            mkWildCase
                (Var active)
                (unrestricted maybeString)
                boolTy
                [Alt (DataAlt nothingDataCon) [] (Var falseDataConId), Alt (DataAlt justDataCon) [value] (mkCoreApps (Var eqString) [Var value, Var mutant])]
        probeBody = mkCoreLams [mutant] (mkCoreApps (Var bindIO) [Type maybeString, Type boolTy, mkCoreApps (Var lookupEnv) [variable], mkCoreLams [active] (mkCoreApps (Var returnIO) [Type boolTy, matched])])
    guardBodies <- traverse (\(identity, guard) -> (,) guard <$> guardBody unsafePerformIO probe identity) guards
    traverse (uncurry embedded) ((probe, probeBody) : guardBodies)

-- | @unsafePerformIO (probe "<id>")@ for the mutant's id.
guardBody :: Id -> Id -> MutantId -> TcM CoreExpr
guardBody unsafePerformIO probe mutant = do
    identity <- mkStringExpr (Text.unpack (renderMutantId mutant))
    pure (mkCoreApps (Var unsafePerformIO) [Type boolTy, mkCoreApps (Var probe) [identity]])

{- | A top-level binding of the binder to the Core expression, embedded in the typechecked syntax tree as the right-hand side of an evidence binding.
It evaluates the expression before it returns the binding.
-}
embedded :: Id -> CoreExpr -> TcM (LHsBind GhcTc)
embedded binder core = do
    liftIO (evaluate (seqExpr core))
    evidence <- newSysLocalId (fsLit "infector_rhs") manyDataConTy (idType binder)
    let body :: HsExpr GhcTc
        body = XExpr (WrapExpr (WpLet (EvBinds (unitBag (mkGivenEvBind evidence (EvExpr core))))) (HsVar noExtField (generated evidence)))
    pure $! generated (VarBind noExtField binder (generated body))

-- | The entity with this name in this module of @ghc-internal@.
internal :: String -> String -> TcM Id
internal moduleName name = tcLookupId =<< lookupOrig (mkModule ghcInternalUnit (mkModuleName moduleName)) (mkVarOcc name)

-- | The value at a generated span, which no source position names.
generated :: (HasAnnotation l) => a -> GenLocated l a
generated = L (noAnnSrcSpan generatedSrcSpan)
