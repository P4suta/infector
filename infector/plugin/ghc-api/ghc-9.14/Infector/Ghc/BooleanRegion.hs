{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Project a typed Boolean expression before instrumentation and specialize its actual switches together.
module Infector.Ghc.BooleanRegion (Region, booleanRegion, sourceRegion, regionInputs, proofEnvironment) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Data (Data, cast, gmapQ)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Builtin.Names (fromIntegerName, gHC_CLASSES, gHC_INTERNAL_BASE, gHC_INTERNAL_NUM, negateName)
import GHC.Builtin.Types (boolTy, falseDataCon, falseDataConId, integerTy, trueDataCon, trueDataConId)
import GHC.Core (Expr (Var))
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.TyCo.Compare (eqType)
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (DynFlags, ways)
import GHC.Driver.Env (HscEnv (hsc_plugins), hsc_units)
import GHC.Driver.Plugins (Plugins (externalPlugins, loadedPlugins, staticPlugins))
import GHC.Driver.Session (GeneralFlag (Opt_EnableRewriteRules, Opt_Hpc, Opt_InsertBreakpoints), gopt)
import GHC.Hs (GRHS (GRHS), GRHSs (GRHSs), GhcTc, HsConDetails (PrefixCon), HsExpr (HsApp, HsCase, HsIf, HsLit, HsOverLit, HsPar, HsVar, NegApp, OpApp, XExpr), HsLit (XLit), HsLitTc (HsInteger), HsLocalBindsLR (EmptyLocalBinds), HsOverLit (OverLit), HsThingRn (OrigExpr), LHsExpr, LMatch, Match (Match), MatchGroup (MG), OverLitTc (OverLitTc), Pat (ConPat), SyntaxExprTc (SyntaxExprTc), XXExprGhcTc (ConLikeTc, ExpandedThingTc, WrapExpr))
import GHC.Parser.Annotation (getLocA)
import GHC.Platform.Ways (Way (WayProf), hasWay)
import GHC.Tc.Types (TcGblEnv (tcg_ev_binds, tcg_imports, tcg_rules))
import GHC.Tc.Types.Evidence (EvBind (EvBind), EvTerm (EvExpr), HsWrapper (WpCompose, WpEvApp, WpHole, WpTyApp))
import GHC.Types.Id (Id, idType)
import GHC.Types.Name (Name, getOccName, isInternalName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (GenLocated (L), generatedSrcSpan, unLoc)
import GHC.Types.Var (varName)
import GHC.Unit.Info (PackageName (PackageName))
import GHC.Unit.Module.Deps (ImportAvails (imp_mods, imp_orphs))
import GHC.Unit.State (lookupPackageName)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule, moduleUnit, toUnitId)
import Infector.Ghc.Switch (switchPosition)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof))
import Infector.Protocol.MutantIdentity (MutantId)
import Language.Haskell.Syntax.Module.Name (mkModuleName)

-- | Exclude compiler observers and modules that can supply nonstandard rewrite rules.
proofEnvironment :: DynFlags -> HscEnv -> TcGblEnv -> Bool
proofEnvironment flags compiler env =
    not (any (`gopt` flags) [Opt_Hpc, Opt_InsertBreakpoints] || hasWay (ways flags) WayProf)
        && length (staticPlugins plugins) + length (externalPlugins plugins) + length (loadedPlugins plugins) == 1
        && null (tcg_rules env)
        && (not (gopt Opt_EnableRewriteRules flags) || all standardModule (Map.keys (imp_mods imports) <> imp_orphs imports))
  where
    imports = tcg_imports env
    plugins = hsc_plugins compiler
    base = lookupPackageName (hsc_units compiler) (PackageName (fsLit "base"))
    standardModule m = moduleUnit m == ghcInternalUnit || Just (toUnitId (moduleUnit m)) == base

type Atom :: Type
data Atom = Symbol Char | Constant Integer | Local Name | Switch MutantId (Maybe Int) | Unsupported
    deriving stock (Eq)

-- | A bounded source term and the slots of its free GHC identifiers.
type Region :: Type
data Region = Region Projection Text (Map Name Char) Text

type Projection :: Type
type Projection = Map Name MutantId -> Maybe MutantId -> LHsExpr GhcTc -> [Atom]

-- | Match only dictionary aliases bound by the typechecker to a concrete instance.
sourceRegion :: TcGblEnv -> LHsExpr GhcTc -> Maybe Region
sourceRegion env = recognize
  where
    aliases = Map.fromList [(varName lhs, varName rhs) | EvBind lhs (EvExpr (Var rhs)) _ <- toList (tcg_ev_binds env)]
    recognize expression =
        booleanRegion expression
            <|> (branches expression >> region "@" ['0' .. '7'] projectBranches expression)
            <|> region "#" ['x'] (projectInteger aliases) expression

-- | Recognize a source region before inserting any switches.
booleanRegion :: LHsExpr GhcTc -> Maybe Region
booleanRegion = region "" ['0' .. '7'] project

region :: Text -> [Char] -> Projection -> LHsExpr GhcTc -> Maybe Region
region prefix alphabet projection expression = do
    let atoms = projection Map.empty Nothing expression
    guard (length (take 65 atoms) <= 64 && Unsupported `notElem` atoms)
    let names = Set.toAscList (Set.fromList [name | Local name <- atoms])
        slots = Map.fromList (zip names alphabet)
    guard (length names <= length alphabet)
    Region projection prefix slots <$> encode slots atoms

-- | Project the rewritten region with every guard for one mutant active at once.
regionInputs :: Map Name MutantId -> Region -> LHsExpr GhcTc -> [(MutantId, ProofInput)]
regionInputs guards (Region projection prefix slots original) rewritten
    | encode slots inactive == Just original = mapMaybe input (Set.toList identifiers)
    | otherwise = []
  where
    inactive = projection guards Nothing rewritten
    identifiers = Set.fromList [identifier | Switch identifier _ <- inactive]
    input identifier = do
        let active = projection guards (Just identifier) rewritten
        changed <- encode slots active
        sites <- sequence [position | Switch key position <- active, key == identifier]
        pure (identifier, LocatedProof sites (prefix <> original) (prefix <> changed))

encode :: Map Name Char -> [Atom] -> Maybe Text
encode slots atoms = do
    let tokens = [atom | atom <- atoms, case atom of Switch{} -> False; _ -> True]
    guard (length (take 65 tokens) <= 64)
    Text.concat <$> traverse token tokens
  where
    token (Symbol c) = Just (Text.singleton c)
    token (Constant n) | abs n < 2 ^ (256 :: Int) = Just ("[" <> Text.pack (show n) <> "]")
    token (Local name) = Text.singleton <$> Map.lookup name slots
    token _ = Nothing

-- | Follow the selected function head before applying the original operands.
application :: Map Name MutantId -> Maybe MutantId -> ([LHsExpr GhcTc] -> HsExpr GhcTc -> [Atom]) -> LHsExpr GhcTc -> [Atom]
application guards active form = spine [] . unLoc
  where
    spine :: [LHsExpr GhcTc] -> HsExpr GhcTc -> [Atom]
    spine args syntax = case syntax of
        HsPar _ inner -> spine args (unLoc inner)
        HsApp _ fn arg -> spine (arg : args) (unLoc fn)
        XExpr (ExpandedThingTc (OrigExpr OpApp{}) expanded) -> spine args expanded
        HsIf _ predicate yes no
            | HsVar _ binder <- unLoc predicate
            , Just key <- Map.lookup (varName (unLoc binder)) guards ->
                Switch key (switchPosition (getLocA binder)) : spine args (unLoc (if Just key == active then yes else no))
        _ -> form args syntax

project :: Projection
project guards active = argument
  where
    argument = application guards active form
    form args syntax = case syntax of
        HsIf _ predicate yes no | null args -> Symbol '?' : concatMap argument [predicate, yes, no]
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

-- | Only exhaustive, unguarded matches on the two actual Bool constructors select a branch.
branches :: LHsExpr GhcTc -> Maybe (LHsExpr GhcTc, LHsExpr GhcTc, LHsExpr GhcTc)
branches expression = case unLoc expression of
    HsPar _ inner -> branches inner
    HsIf _ p yes no -> Just (p, yes, no)
    HsCase _ p (MG _ (L _ [first, second])) -> do
        (a, left) <- alternative first
        (b, right) <- alternative second
        guard (a /= b)
        pure (if a then (p, left, right) else (p, right, left))
    _ -> Nothing
  where
    alternative :: LMatch GhcTc (LHsExpr GhcTc) -> Maybe (Bool, LHsExpr GhcTc)
    alternative (L _ (Match _ _ (L _ [L _ (ConPat _ (L _ (RealDataCon constructor)) (PrefixCon []))]) (GRHSs _ (L _ (GRHS _ [] rhs) :| []) (EmptyLocalBinds _))))
        | constructor == trueDataCon = Just (True, rhs)
        | constructor == falseDataCon = Just (False, rhs)
    alternative _ = Nothing

projectBranches :: Projection
projectBranches guards active = walk
  where
    walk expression
        | Just (p, yes, no) <- branches expression
        , let predicate = project guards active p
        , validPredicate predicate =
            Symbol '?' : predicate <> walk yes <> walk no
        | otherwise =
            let sites = markers expression
                changed = or [Just key == active | Switch key _ <- sites]
             in Symbol (if changed then 'v' else 'u') : sites
    validPredicate atoms = length (take 65 tokens) <= 64 && Unsupported `notElem` tokens
      where
        tokens = [atom | atom <- atoms, case atom of Switch{} -> False; _ -> True]
    markers :: (Data a) => a -> [Atom]
    markers node
        | Map.null guards = []
        | Just (HsVar _ binder) <- cast node :: Maybe (HsExpr GhcTc) =
            [Switch key (switchPosition (getLocA binder)) | Just key <- [Map.lookup (varName (unLoc binder)) guards]]
        | Just _ <- cast node :: Maybe Id = []
        | otherwise = concat (gmapQ markers node)

projectInteger :: Map Name Name -> Projection
projectInteger aliases guards active = argument
  where
    argument = application guards active form
    form args syntax = case (args, syntax) of
        ([left, right], _)
            | Just name <- method syntax
            , Just defining <- nameModule_maybe name
            , Just symbol <- lookup (defining, occNameString (getOccName name)) operators ->
                Symbol symbol : argument left <> argument right
        ([], HsVar _ (L _ identifier))
            | isInternalName (varName identifier), eqType (idType identifier) integerTy -> [Local (varName identifier)]
        ([], HsOverLit _ (OverLit (OverLitTc False witness ty) _))
            | eqType ty integerTy -> literal witness
        ([], HsLit _ (XLit (HsInteger _ n ty))) | eqType ty integerTy -> [Constant n]
        ([], NegApp _ inner (SyntaxExprTc negateExpression [WpHole] WpHole))
            | method negateExpression == Just negateName -> Symbol '-' : Constant 0 : argument inner
        _ -> [Unsupported]
    literal :: HsExpr GhcTc -> [Atom]
    literal (HsApp _ conversion value)
        | method (unLoc conversion) == Just fromIntegerName
        , HsLit _ (XLit (HsInteger _ n ty)) <- unLoc value
        , eqType ty integerTy =
            [Constant n]
    literal (HsLit _ (XLit (HsInteger _ n ty))) | eqType ty integerTy = [Constant n]
    literal _ = [Unsupported]
    method :: HsExpr GhcTc -> Maybe Name
    method (XExpr (WrapExpr (WpCompose (WpEvApp (EvExpr (Var evidence))) (WpTyApp ty)) (HsVar _ binder)))
        | eqType ty integerTy
        , let name = varName (unLoc binder)
        , Just dictionary <- resolve Set.empty (varName evidence)
        , (nameModule_maybe name == Just gHC_INTERNAL_NUM && standard gHC_INTERNAL_NUM "$fNumInteger" dictionary)
            || (nameModule_maybe name == Just gHC_CLASSES && standard integerModule "$fOrdInteger" dictionary) =
            Just name
    method _ = Nothing
    resolve visited name
        | name `Set.member` visited = Nothing
        | Just next <- Map.lookup name aliases = resolve (Set.insert name visited) next
        | otherwise = Just name
    integerModule = mkModule ghcInternalUnit (mkModuleName "GHC.Internal.Bignum.Integer")
    operators :: [((Module, String), Char)]
    operators = [((gHC_INTERNAL_NUM, "+"), '+'), ((gHC_INTERNAL_NUM, "-"), '-'), ((gHC_CLASSES, "<"), '<'), ((gHC_CLASSES, "<="), 'l'), ((gHC_CLASSES, ">"), '>'), ((gHC_CLASSES, ">="), 'g')]
