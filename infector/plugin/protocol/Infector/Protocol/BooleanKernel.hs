{-# OPTIONS_GHC -Wno-missing-kind-signatures -Wno-missing-role-annotations #-}

{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Eta reduce" -}
{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}
{- HLINT ignore "Use const" -}
{- HLINT ignore "Use lambda-case" -}

-- | Rocq generates the Boolean equivalence checker and campaign scheduler.
module Infector.Protocol.BooleanKernel (Slot (..), Expr (..), Choice (..), Plan (..), equivalent, equivalent_branches, schedule, exact_positions) where

import Prelude qualified

__ :: any
__ = Prelude.error "Logical or arity value used"

fst :: ((,) a1 a2) -> a1
fst p =
    case p of
        (,) x _ -> x

snd :: ((,) a1 a2) -> a2
snd p =
    case p of
        (,) _ y -> y

list_rect :: a2 -> (a1 -> (([]) a1) -> a2 -> a2) -> (([]) a1) -> a2
list_rect f f0 l =
    case l of
        ([]) -> f
        (:) y l0 -> f0 y l0 (list_rect f f0 l0)

list_rec :: a2 -> (a1 -> (([]) a1) -> a2 -> a2) -> (([]) a1) -> a2
list_rec =
    list_rect

length :: (([]) a1) -> Prelude.Integer
length l =
    case l of
        ([]) -> 0
        (:) _ l' -> Prelude.succ (length l')

app :: (([]) a1) -> (([]) a1) -> ([]) a1
app l m =
    case l of
        ([]) -> m
        (:) a l1 -> (:) a (app l1 m)

sumbool_rect :: (() -> a1) -> (() -> a1) -> Prelude.Bool -> a1
sumbool_rect f f0 s =
    case s of
        Prelude.True -> f __
        Prelude.False -> f0 __

sumbool_rec :: (() -> a1) -> (() -> a1) -> Prelude.Bool -> a1
sumbool_rec =
    sumbool_rect

eqb :: Prelude.Bool -> Prelude.Bool -> Prelude.Bool
eqb b1 b2 =
    case b1 of
        Prelude.True -> b2
        Prelude.False ->
            case b2 of
                Prelude.True -> Prelude.False
                Prelude.False -> Prelude.True

seq :: Prelude.Integer -> Prelude.Integer -> ([]) Prelude.Integer
seq start len =
    (\fO fS n -> if n Prelude.== 0 then fO () else fS (n Prelude.- 1))
        (\_ -> ([]))
        (\len0 -> (:) start (seq (Prelude.succ start) len0))
        len

in_dec :: (a1 -> a1 -> Prelude.Bool) -> a1 -> (([]) a1) -> Prelude.Bool
in_dec h a l =
    list_rec
        Prelude.False
        ( \a0 _ iHl ->
            let s = h a0 a
             in case s of
                    Prelude.True -> Prelude.True
                    Prelude.False -> iHl
        )
        l

list_eq_dec ::
    (a1 -> a1 -> Prelude.Bool) ->
    (([]) a1) ->
    (([]) a1) ->
    Prelude.Bool
list_eq_dec eq_dec l l' =
    list_rect
        ( \x ->
            case x of
                ([]) -> Prelude.True
                (:) _ _ -> Prelude.False
        )
        ( \a _ x x0 ->
            case x0 of
                ([]) -> Prelude.False
                (:) a0 l0 ->
                    sumbool_rec
                        ( \_ ->
                            sumbool_rec (\_ -> Prelude.True) (\_ -> Prelude.False) (x l0)
                        )
                        ( \_ ->
                            Prelude.False
                        )
                        (eq_dec a a0)
        )
        l
        l'

forallb :: (a1 -> Prelude.Bool) -> (([]) a1) -> Prelude.Bool
forallb f l =
    case l of
        ([]) -> Prelude.True
        (:) a l0 -> (Prelude.&&) (f a) (forallb f l0)

partition :: (a1 -> Prelude.Bool) -> (([]) a1) -> (,) (([]) a1) (([]) a1)
partition f l =
    case l of
        ([]) -> (,) ([]) ([])
        (:) x tl ->
            case partition f tl of
                (,) g d ->
                    case f x of
                        Prelude.True -> (,) ((:) x g) d
                        Prelude.False -> (,) g ((:) x d)

data Slot
    = A
    | B
    | C
    | D
    | E
    | F
    | G
    | H

slot_rect :: a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> Slot -> a1
slot_rect f f0 f1 f2 f3 f4 f5 f6 s =
    case s of
        A -> f
        B -> f0
        C -> f1
        D -> f2
        E -> f3
        F -> f4
        G -> f5
        H -> f6

slot_rec :: a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> a1 -> Slot -> a1
slot_rec =
    slot_rect

slot_eq :: Slot -> Slot -> Prelude.Bool
slot_eq x y =
    slot_rec
        ( \x0 -> case x0 of
            A -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            B -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            C -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            D -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            E -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            F -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            G -> Prelude.True
            _ -> Prelude.False
        )
        ( \x0 -> case x0 of
            H -> Prelude.True
            _ -> Prelude.False
        )
        x
        y

data Inputs0 t
    = Inputs t t t t t t t t

fetch :: (Inputs0 a1) -> Slot -> a1
fetch rho i =
    case rho of
        Inputs va vb vc vd ve vf vg vh ->
            case i of
                A -> va
                B -> vb
                C -> vc
                D -> vd
                E -> ve
                F -> vf
                G -> vg
                H -> vh

data Expr
    = Literal Prelude.Bool
    | InputVar Slot
    | Negate Expr
    | Conjoin Expr Expr
    | Disjoin Expr Expr
    | Branch Expr Expr Expr

nodes :: Expr -> Prelude.Integer
nodes x =
    case x of
        Negate t -> Prelude.succ (nodes t)
        Conjoin l r -> Prelude.succ ((Prelude.+) (nodes l) (nodes r))
        Disjoin l r -> Prelude.succ ((Prelude.+) (nodes l) (nodes r))
        Branch p l r ->
            Prelude.succ
                ((Prelude.+) ((Prelude.+) (nodes p) (nodes l)) (nodes r))
        _ -> Prelude.succ 0

data Tree
    = Return Prelude.Bool
    | Ask Slot (Prelude.Bool -> Tree)

bind :: Tree -> (Prelude.Bool -> Tree) -> Tree
bind t k =
    case t of
        Return v -> k v
        Ask i next -> Ask i (\v -> bind (next v) k)

compile :: Expr -> Tree
compile x =
    case x of
        Literal v -> Return v
        InputVar i -> Ask i (\x0 -> Return x0)
        Negate t -> bind (compile t) (\v -> Return (Prelude.not v))
        Conjoin l r ->
            bind
                (compile l)
                ( \v ->
                    case v of
                        Prelude.True -> compile r
                        Prelude.False -> Return Prelude.False
                )
        Disjoin l r ->
            bind
                (compile l)
                ( \v ->
                    case v of
                        Prelude.True -> Return Prelude.True
                        Prelude.False -> compile r
                )
        Branch p l r ->
            bind
                (compile p)
                ( \v ->
                    case v of
                        Prelude.True -> compile l
                        Prelude.False -> compile r
                )

trace ::
    (Inputs0 Prelude.Bool) ->
    (([]) Slot) ->
    Tree ->
    (,)
        (([]) Slot)
        Prelude.Bool
trace rho seen t =
    case t of
        Return v -> (,) ([]) v
        Ask i next ->
            let k = next (fetch rho i)
             in case in_dec slot_eq i seen of
                    Prelude.True -> trace rho seen k
                    Prelude.False ->
                        case trace rho ((:) i seen) k of
                            (,) tail v -> (,) ((:) i tail) v

same ::
    ((,) (([]) Slot) Prelude.Bool) ->
    ((,) (([]) Slot) Prelude.Bool) ->
    Prelude.Bool
same x y =
    case list_eq_dec slot_eq (fst x) (fst y) of
        Prelude.True -> eqb (snd x) (snd y)
        Prelude.False -> Prelude.False

both :: (Prelude.Bool -> Prelude.Bool) -> Prelude.Bool
both k =
    (Prelude.&&) (k Prelude.False) (k Prelude.True)

assignments :: ((Inputs0 Prelude.Bool) -> Prelude.Bool) -> Prelude.Bool
assignments k =
    both
        ( \va ->
            both
                ( \vb ->
                    both
                        ( \vc ->
                            both
                                ( \vd ->
                                    both
                                        ( \ve ->
                                            both
                                                ( \vf ->
                                                    both (\vg -> both (\vh -> k (Inputs va vb vc vd ve vf vg vh)))
                                                )
                                        )
                                )
                        )
                )
        )

equivalent :: Expr -> Expr -> Prelude.Bool
equivalent l r =
    (Prelude.&&)
        ( (Prelude.&&)
            ( (Prelude.<=)
                (nodes l)
                ( Prelude.succ
                    ( Prelude.succ
                        ( Prelude.succ
                            ( Prelude.succ
                                ( Prelude.succ
                                    ( Prelude.succ
                                        ( Prelude.succ
                                            ( Prelude.succ
                                                ( Prelude.succ
                                                    ( Prelude.succ
                                                        ( Prelude.succ
                                                            ( Prelude.succ
                                                                ( Prelude.succ
                                                                    ( Prelude.succ
                                                                        ( Prelude.succ
                                                                            ( Prelude.succ
                                                                                ( Prelude.succ
                                                                                    ( Prelude.succ
                                                                                        ( Prelude.succ
                                                                                            ( Prelude.succ
                                                                                                ( Prelude.succ
                                                                                                    ( Prelude.succ
                                                                                                        ( Prelude.succ
                                                                                                            ( Prelude.succ
                                                                                                                ( Prelude.succ
                                                                                                                    ( Prelude.succ
                                                                                                                        ( Prelude.succ
                                                                                                                            ( Prelude.succ
                                                                                                                                ( Prelude.succ
                                                                                                                                    ( Prelude.succ
                                                                                                                                        ( Prelude.succ
                                                                                                                                            ( Prelude.succ
                                                                                                                                                ( Prelude.succ
                                                                                                                                                    ( Prelude.succ
                                                                                                                                                        ( Prelude.succ
                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                                                0
                                                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                                                )
                                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                                )
                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                )
                                                                                                                                                                                                                            )
                                                                                                                                                                                                                        )
                                                                                                                                                                                                                    )
                                                                                                                                                                                                                )
                                                                                                                                                                                                            )
                                                                                                                                                                                                        )
                                                                                                                                                                                                    )
                                                                                                                                                                                                )
                                                                                                                                                                                            )
                                                                                                                                                                                        )
                                                                                                                                                                                    )
                                                                                                                                                                                )
                                                                                                                                                                            )
                                                                                                                                                                        )
                                                                                                                                                                    )
                                                                                                                                                                )
                                                                                                                                                            )
                                                                                                                                                        )
                                                                                                                                                    )
                                                                                                                                                )
                                                                                                                                            )
                                                                                                                                        )
                                                                                                                                    )
                                                                                                                                )
                                                                                                                            )
                                                                                                                        )
                                                                                                                    )
                                                                                                                )
                                                                                                            )
                                                                                                        )
                                                                                                    )
                                                                                                )
                                                                                            )
                                                                                        )
                                                                                    )
                                                                                )
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
            ( (Prelude.<=)
                (nodes r)
                ( Prelude.succ
                    ( Prelude.succ
                        ( Prelude.succ
                            ( Prelude.succ
                                ( Prelude.succ
                                    ( Prelude.succ
                                        ( Prelude.succ
                                            ( Prelude.succ
                                                ( Prelude.succ
                                                    ( Prelude.succ
                                                        ( Prelude.succ
                                                            ( Prelude.succ
                                                                ( Prelude.succ
                                                                    ( Prelude.succ
                                                                        ( Prelude.succ
                                                                            ( Prelude.succ
                                                                                ( Prelude.succ
                                                                                    ( Prelude.succ
                                                                                        ( Prelude.succ
                                                                                            ( Prelude.succ
                                                                                                ( Prelude.succ
                                                                                                    ( Prelude.succ
                                                                                                        ( Prelude.succ
                                                                                                            ( Prelude.succ
                                                                                                                ( Prelude.succ
                                                                                                                    ( Prelude.succ
                                                                                                                        ( Prelude.succ
                                                                                                                            ( Prelude.succ
                                                                                                                                ( Prelude.succ
                                                                                                                                    ( Prelude.succ
                                                                                                                                        ( Prelude.succ
                                                                                                                                            ( Prelude.succ
                                                                                                                                                ( Prelude.succ
                                                                                                                                                    ( Prelude.succ
                                                                                                                                                        ( Prelude.succ
                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                                ( Prelude.succ
                                                                                                                                                                                                                                                                    ( Prelude.succ
                                                                                                                                                                                                                                                                        ( Prelude.succ
                                                                                                                                                                                                                                                                            ( Prelude.succ
                                                                                                                                                                                                                                                                                0
                                                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                                                )
                                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                                )
                                                                                                                                                                                                                                            )
                                                                                                                                                                                                                                        )
                                                                                                                                                                                                                                    )
                                                                                                                                                                                                                                )
                                                                                                                                                                                                                            )
                                                                                                                                                                                                                        )
                                                                                                                                                                                                                    )
                                                                                                                                                                                                                )
                                                                                                                                                                                                            )
                                                                                                                                                                                                        )
                                                                                                                                                                                                    )
                                                                                                                                                                                                )
                                                                                                                                                                                            )
                                                                                                                                                                                        )
                                                                                                                                                                                    )
                                                                                                                                                                                )
                                                                                                                                                                            )
                                                                                                                                                                        )
                                                                                                                                                                    )
                                                                                                                                                                )
                                                                                                                                                            )
                                                                                                                                                        )
                                                                                                                                                    )
                                                                                                                                                )
                                                                                                                                            )
                                                                                                                                        )
                                                                                                                                    )
                                                                                                                                )
                                                                                                                            )
                                                                                                                        )
                                                                                                                    )
                                                                                                                )
                                                                                                            )
                                                                                                        )
                                                                                                    )
                                                                                                )
                                                                                            )
                                                                                        )
                                                                                    )
                                                                                )
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
        ( assignments
            ( \rho ->
                same (trace rho ([]) (compile l)) (trace rho ([]) (compile r))
            )
        )

data Plan id
    = SkipSuites (([]) id)
    | RunBaselines (([]) id) id (([]) id)

schedule :: (a1 -> Prelude.Bool) -> (([]) a1) -> Plan a1
schedule certified selected =
    case partition certified selected of
        (,) proven measured ->
            case measured of
                ([]) -> SkipSuites proven
                (:) first remaining -> RunBaselines proven first remaining

exact_positions :: Prelude.Integer -> (([]) Prelude.Integer) -> Prelude.Bool
exact_positions count positions =
    (Prelude.&&)
        ( (Prelude.&&)
            (Prelude.not ((Prelude.==) count 0))
            ((Prelude.==) (length positions) count)
        )
        ( case list_eq_dec
            (Prelude.==)
            positions
            (seq (Prelude.succ 0) (length positions)) of
            Prelude.True -> Prelude.True
            Prelude.False -> Prelude.False
        )

data Choice
    = Opaque Prelude.Integer
    | Decide Expr Choice Choice

labels :: Choice -> ([]) Prelude.Integer
labels c =
    case c of
        Opaque n -> (:) n ([])
        Decide _ l r -> app (labels l) (labels r)

probe :: Prelude.Integer -> Choice -> Expr
probe key c =
    case c of
        Opaque n -> Literal ((Prelude.==) n key)
        Decide test yes no -> Branch test (probe key yes) (probe key no)

equivalent_branches :: Choice -> Choice -> Prelude.Bool
equivalent_branches l r =
    forallb (\key -> equivalent (probe key l) (probe key r)) ((:) 0 (labels l))
