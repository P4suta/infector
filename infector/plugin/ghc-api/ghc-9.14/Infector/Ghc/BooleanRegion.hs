{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Project a typed Boolean expression before instrumentation and specialize its actual switches together.
module Infector.Ghc.BooleanRegion (Region, booleanRegion, regionInputs, proofEnvironment) where

import Control.Monad (guard)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Builtin.Names (gHC_CLASSES, gHC_INTERNAL_BASE)
import GHC.Builtin.Types (boolTy, falseDataCon, falseDataConId, trueDataCon, trueDataConId)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.TyCo.Compare (eqType)
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (DynFlags, ways)
import GHC.Driver.Env (HscEnv (hsc_plugins), hsc_units)
import GHC.Driver.Plugins (Plugins (externalPlugins, loadedPlugins, staticPlugins))
import GHC.Driver.Session (GeneralFlag (Opt_EnableRewriteRules, Opt_Hpc, Opt_InsertBreakpoints), gopt)
import GHC.Hs (GhcTc, HsExpr (HsApp, HsIf, HsPar, HsVar, OpApp, XExpr), HsThingRn (OrigExpr), LHsExpr, XXExprGhcTc (ConLikeTc, ExpandedThingTc, WrapExpr))
import GHC.Parser.Annotation (getLocA)
import GHC.Platform.Ways (Way (WayProf), hasWay)
import GHC.Tc.Types (TcGblEnv (tcg_imports, tcg_rules))
import GHC.Tc.Types.Evidence (HsWrapper (WpTyApp))
import GHC.Types.Id (idType)
import GHC.Types.Name (Name, getOccName, isInternalName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (generatedSrcSpan, unLoc)
import GHC.Types.Var (varName)
import GHC.Unit.Info (PackageName (PackageName))
import GHC.Unit.Module.Deps (ImportAvails (imp_mods, imp_orphs))
import GHC.Unit.State (lookupPackageName)
import GHC.Unit.Types (Module, ghcInternalUnit, moduleUnit, toUnitId)
import Infector.Ghc.Switch (switchPosition)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof))
import Infector.Protocol.MutantIdentity (MutantId)

-- | Exclude compiler observers and modules that can supply nonstandard rewrite rules.
proofEnvironment :: DynFlags -> HscEnv -> TcGblEnv -> Bool
proofEnvironment flags compiler env =
    not (any (`gopt` flags) [Opt_Hpc, Opt_InsertBreakpoints] || hasWay (ways flags) WayProf)
        && length (staticPlugins plugins) + length (externalPlugins plugins) + length (loadedPlugins plugins) == 1
        && null (tcg_rules env)
        && (not (gopt Opt_EnableRewriteRules flags) || all standard (Map.keys (imp_mods imports) <> imp_orphs imports))
  where
    imports = tcg_imports env
    plugins = hsc_plugins compiler
    base = lookupPackageName (hsc_units compiler) (PackageName (fsLit "base"))
    standard m = moduleUnit m == ghcInternalUnit || Just (toUnitId (moduleUnit m)) == base

type Atom :: Type
data Atom = Symbol Char | Local Name | Switch MutantId (Maybe Int) | Unsupported
    deriving stock (Eq)

-- | A bounded source term and the slots of its free GHC identifiers.
type Region :: Type
data Region = Region (Map Name Char) Text

-- | Recognize a source region before inserting any switches.
booleanRegion :: LHsExpr GhcTc -> Maybe Region
booleanRegion expression = do
    let atoms = project Map.empty Nothing expression
    guard (length (take 65 atoms) <= 64)
    let names = Set.toAscList (Set.fromList [name | Local name <- atoms])
        slots = Map.fromList (zip names ['0' .. '7'])
    guard (length names <= 8)
    Region slots <$> encode slots atoms

-- | Project the rewritten region with every guard for one mutant active at once.
regionInputs :: Map Name MutantId -> Region -> LHsExpr GhcTc -> [(MutantId, ProofInput)]
regionInputs guards (Region slots original) rewritten
    | encode slots inactive == Just original = mapMaybe input (Set.toList identifiers)
    | otherwise = []
  where
    inactive = project guards Nothing rewritten
    identifiers = Set.fromList [identifier | Switch identifier _ <- inactive]
    input identifier = do
        let active = project guards (Just identifier) rewritten
        changed <- encode slots active
        sites <- sequence [position | Switch key position <- active, key == identifier]
        pure (identifier, LocatedProof sites original changed)

encode :: Map Name Char -> [Atom] -> Maybe Text
encode slots atoms = do
    let tokens = [atom | atom <- atoms, case atom of Switch{} -> False; _ -> True]
    guard (length (take 65 tokens) <= 64)
    Text.pack <$> traverse token tokens
  where
    token (Symbol c) = Just c
    token (Local name) = Map.lookup name slots
    token _ = Nothing

project :: Map Name MutantId -> Maybe MutantId -> LHsExpr GhcTc -> [Atom]
project guards active = spine [] . unLoc
  where
    argument :: LHsExpr GhcTc -> [Atom]
    argument = spine [] . unLoc
    spine :: [LHsExpr GhcTc] -> HsExpr GhcTc -> [Atom]
    spine args syntax = case syntax of
        HsPar _ inner -> spine args (unLoc inner)
        HsApp _ fn arg -> spine (arg : args) (unLoc fn)
        XExpr (ExpandedThingTc (OrigExpr OpApp{}) expanded) -> spine args expanded
        HsIf _ predicate yes no
            | HsVar _ binder <- unLoc predicate
            , Just key <- Map.lookup (varName (unLoc binder)) guards ->
                Switch key (switchPosition (getLocA binder)) : spine args (unLoc (if Just key == active then yes else no))
            | null args -> Symbol '?' : concatMap argument [predicate, yes, no]
        XExpr (WrapExpr (WpTyApp ty) (HsVar _ binder))
            | [arg] <- args, getLocA binder == generatedSrcSpan, eqType ty boolTy, standard gHC_INTERNAL_BASE "id" (varName (unLoc binder)) -> argument arg
        HsVar _ binder ->
            let identifier = unLoc binder
                name = varName identifier
             in case args of
                    [left, right]
                        | standard gHC_CLASSES "&&" name -> Symbol '&' : argument left <> argument right
                        | standard gHC_CLASSES "||" name -> Symbol '|' : argument left <> argument right
                    [arg] | standard gHC_CLASSES "not" name -> Symbol '!' : argument arg
                    []
                        | identifier == trueDataConId -> [Symbol 't']
                        | identifier == falseDataConId -> [Symbol 'f']
                        | isInternalName name && eqType (idType identifier) boolTy -> [Local name]
                    _ -> [Unsupported]
        XExpr (ConLikeTc (RealDataCon constructor) [] [])
            | null args, constructor == trueDataCon -> [Symbol 't']
            | null args, constructor == falseDataCon -> [Symbol 'f']
        _ -> [Unsupported]
    standard :: Module -> String -> Name -> Bool
    standard defining spelling name = nameModule_maybe name == Just defining && occNameString (getOccName name) == spelling
