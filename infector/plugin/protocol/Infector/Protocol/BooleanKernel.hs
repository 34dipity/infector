{-# OPTIONS_GHC -Wno-missing-kind-signatures -Wno-missing-role-annotations #-}

{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Eta reduce" -}
{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}
{- HLINT ignore "Use const" -}
{- HLINT ignore "Use lambda-case" -}
{- HLINT ignore "Use record patterns" -}

-- | Rocq generates the equivalence checkers and campaign scheduler.
module Infector.Protocol.BooleanKernel (Slot (..), Expr (..), Choice (..), Positive (..), Z (..), Number (..), Boundary (..), Calculation (..), Plan (..), Scalar (..), Relation_kind (..), Predicate (..), Path (..), equivalent, equivalent_branches, integer_equivalent, guarded_equivalent, scalar_equivalent, schedule, representative, exact_positions) where

import Prelude qualified

__ :: any
__ = Prelude.error "Logical or arity value used"

prod_rect :: (a1 -> a2 -> a3) -> ((,) a1 a2) -> a3
prod_rect f p =
    case p of
        (,) a b -> f a b

prod_rec :: (a1 -> a2 -> a3) -> ((,) a1 a2) -> a3
prod_rec =
    prod_rect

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

data Comparison
    = Eq
    | Lt
    | Gt

compOpp :: Comparison -> Comparison
compOpp r =
    case r of
        Eq -> Eq
        Lt -> Gt
        Gt -> Lt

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

-- | A positive integer in binary with the low bit on the outside.
data Positive
    = XI Positive
    | XO Positive
    | XH

positive_rect ::
    (Positive -> a1 -> a1) ->
    (Positive -> a1 -> a1) ->
    a1 ->
    Positive ->
    a1
positive_rect f f0 f1 p =
    case p of
        XI p0 -> f p0 (positive_rect f f0 f1 p0)
        XO p0 -> f0 p0 (positive_rect f f0 f1 p0)
        XH -> f1

positive_rec ::
    (Positive -> a1 -> a1) ->
    (Positive -> a1 -> a1) ->
    a1 ->
    Positive ->
    a1
positive_rec =
    positive_rect

-- | A signed integer with a separate constructor for zero.
data Z
    = Z0
    | Zpos Positive
    | Zneg Positive

z_rect :: a1 -> (Positive -> a1) -> (Positive -> a1) -> Z -> a1
z_rect f f0 f1 z =
    case z of
        Z0 -> f
        Zpos p -> f0 p
        Zneg p -> f1 p

z_rec :: a1 -> (Positive -> a1) -> (Positive -> a1) -> Z -> a1
z_rec =
    z_rect

succ :: Positive -> Positive
succ x =
    case x of
        XI p -> XO (succ p)
        XO p -> XI p
        XH -> XO XH

add :: Positive -> Positive -> Positive
add x y =
    case x of
        XI p ->
            case y of
                XI q -> XO (add_carry p q)
                XO q -> XI (add p q)
                XH -> XO (succ p)
        XO p ->
            case y of
                XI q -> XI (add p q)
                XO q -> XO (add p q)
                XH -> XI p
        XH -> case y of
            XI q -> XO (succ q)
            XO q -> XI q
            XH -> XO XH

add_carry :: Positive -> Positive -> Positive
add_carry x y =
    case x of
        XI p ->
            case y of
                XI q -> XI (add_carry p q)
                XO q -> XO (add_carry p q)
                XH -> XI (succ p)
        XO p ->
            case y of
                XI q -> XO (add_carry p q)
                XO q -> XI (add p q)
                XH -> XO (succ p)
        XH -> case y of
            XI q -> XI (succ q)
            XO q -> XO (succ q)
            XH -> XI XH

pred_double :: Positive -> Positive
pred_double x =
    case x of
        XI p -> XI (XO p)
        XO p -> XI (pred_double p)
        XH -> XH

mul :: Positive -> Positive -> Positive
mul x y =
    case x of
        XI p -> add y (XO (mul p y))
        XO p -> XO (mul p y)
        XH -> y

compare_cont :: Comparison -> Positive -> Positive -> Comparison
compare_cont r x y =
    case x of
        XI p ->
            case y of
                XI q -> compare_cont r p q
                XO q -> compare_cont Gt p q
                XH -> Gt
        XO p ->
            case y of
                XI q -> compare_cont Lt p q
                XO q -> compare_cont r p q
                XH -> Gt
        XH -> case y of
            XH -> r
            _ -> Lt

compare :: Positive -> Positive -> Comparison
compare =
    compare_cont Eq

eqb0 :: Positive -> Positive -> Prelude.Bool
eqb0 p q =
    case p of
        XI p0 -> case q of
            XI q0 -> eqb0 p0 q0
            _ -> Prelude.False
        XO p0 -> case q of
            XO q0 -> eqb0 p0 q0
            _ -> Prelude.False
        XH -> case q of
            XH -> Prelude.True
            _ -> Prelude.False

pred_double0 :: Positive -> Positive
pred_double0 x =
    case x of
        XI p -> XI (XO p)
        XO p -> XI (pred_double0 p)
        XH -> XH

data Mask
    = IsNul
    | IsPos Positive
    | IsNeg

succ_double_mask :: Mask -> Mask
succ_double_mask x =
    case x of
        IsNul -> IsPos XH
        IsPos p -> IsPos (XI p)
        IsNeg -> IsNeg

double_mask :: Mask -> Mask
double_mask x =
    case x of
        IsPos p -> IsPos (XO p)
        x0 -> x0

double_pred_mask :: Positive -> Mask
double_pred_mask x =
    case x of
        XI p -> IsPos (XO (XO p))
        XO p -> IsPos (XO (pred_double0 p))
        XH -> IsNul

sub_mask :: Positive -> Positive -> Mask
sub_mask x y =
    case x of
        XI p ->
            case y of
                XI q -> double_mask (sub_mask p q)
                XO q -> succ_double_mask (sub_mask p q)
                XH -> IsPos (XO p)
        XO p ->
            case y of
                XI q -> succ_double_mask (sub_mask_carry p q)
                XO q -> double_mask (sub_mask p q)
                XH -> IsPos (pred_double0 p)
        XH -> case y of
            XH -> IsNul
            _ -> IsNeg

sub_mask_carry :: Positive -> Positive -> Mask
sub_mask_carry x y =
    case x of
        XI p ->
            case y of
                XI q -> succ_double_mask (sub_mask_carry p q)
                XO q -> double_mask (sub_mask p q)
                XH -> IsPos (pred_double0 p)
        XO p ->
            case y of
                XI q -> double_mask (sub_mask_carry p q)
                XO q -> succ_double_mask (sub_mask_carry p q)
                XH -> double_pred_mask p
        XH -> IsNeg

sub :: Positive -> Positive -> Positive
sub x y =
    case sub_mask x y of
        IsPos z -> z
        _ -> XH

compare_cont0 :: Comparison -> Positive -> Positive -> Comparison
compare_cont0 r x y =
    case x of
        XI p ->
            case y of
                XI q -> compare_cont0 r p q
                XO q -> compare_cont0 Gt p q
                XH -> Gt
        XO p ->
            case y of
                XI q -> compare_cont0 Lt p q
                XO q -> compare_cont0 r p q
                XH -> Gt
        XH -> case y of
            XH -> r
            _ -> Lt

compare0 :: Positive -> Positive -> Comparison
compare0 =
    compare_cont0 Eq

size_nat :: Positive -> Prelude.Integer
size_nat p =
    case p of
        XI p0 -> Prelude.succ (size_nat p0)
        XO p0 -> Prelude.succ (size_nat p0)
        XH -> Prelude.succ 0

gcdn :: Prelude.Integer -> Positive -> Positive -> Positive
gcdn n a b =
    (\atZero atSucc scrutinee -> if scrutinee Prelude.== 0 then atZero () else atSucc (scrutinee Prelude.- 1))
        (\_ -> XH)
        ( \n0 ->
            case a of
                XI a' ->
                    case b of
                        XI b' ->
                            case compare0 a' b' of
                                Eq -> a
                                Lt -> gcdn n0 (sub b' a') a
                                Gt -> gcdn n0 (sub a' b') b
                        XO b0 -> gcdn n0 a b0
                        XH -> XH
                XO a0 ->
                    case b of
                        XI _ -> gcdn n0 a0 b
                        XO b0 -> XO (gcdn n0 a0 b0)
                        XH -> XH
                XH -> XH
        )
        n

gcd :: Positive -> Positive -> Positive
gcd a b =
    gcdn ((Prelude.+) (size_nat a) (size_nat b)) a b

eq_dec :: Positive -> Positive -> Prelude.Bool
eq_dec x y =
    positive_rec
        ( \_ x0 x1 ->
            case x1 of
                XI p -> sumbool_rec (\_ -> Prelude.True) (\_ -> Prelude.False) (x0 p)
                _ -> Prelude.False
        )
        ( \_ x0 x1 ->
            case x1 of
                XO p -> sumbool_rec (\_ -> Prelude.True) (\_ -> Prelude.False) (x0 p)
                _ -> Prelude.False
        )
        ( \x0 ->
            case x0 of
                XH -> Prelude.True
                _ -> Prelude.False
        )
        x
        y

map :: (a1 -> a2) -> (([]) a1) -> ([]) a2
map f l =
    case l of
        ([]) -> ([])
        (:) a l0 -> (:) (f a) (map f l0)

seq :: Prelude.Integer -> Prelude.Integer -> ([]) Prelude.Integer
seq start len =
    (\atZero atSucc scrutinee -> if scrutinee Prelude.== 0 then atZero () else atSucc (scrutinee Prelude.- 1))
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
list_eq_dec eq_dec1 l l' =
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
                        (eq_dec1 a a0)
        )
        l
        l'

fold_left :: (a1 -> a2 -> a1) -> (([]) a2) -> a1 -> a1
fold_left f l a0 =
    case l of
        ([]) -> a0
        (:) b l0 -> fold_left f l0 (f a0 b)

fold_right :: (a2 -> a1 -> a1) -> a1 -> (([]) a2) -> a1
fold_right f a0 l =
    case l of
        ([]) -> a0
        (:) b l0 -> f b (fold_right f a0 l0)

filter :: (a1 -> Prelude.Bool) -> (([]) a1) -> ([]) a1
filter f l =
    case l of
        ([]) -> ([])
        (:) x l0 ->
            case f x of
                Prelude.True -> (:) x (filter f l0)
                Prelude.False -> filter f l0

find :: (a1 -> Prelude.Bool) -> (([]) a1) -> Prelude.Maybe a1
find f l =
    case l of
        ([]) -> Prelude.Nothing
        (:) x tl ->
            case f x of
                Prelude.True -> Prelude.Just x
                Prelude.False -> find f tl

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

double :: Z -> Z
double x =
    case x of
        Z0 -> Z0
        Zpos p -> Zpos (XO p)
        Zneg p -> Zneg (XO p)

succ_double :: Z -> Z
succ_double x =
    case x of
        Z0 -> Zpos XH
        Zpos p -> Zpos (XI p)
        Zneg p -> Zneg (pred_double p)

pred_double1 :: Z -> Z
pred_double1 x =
    case x of
        Z0 -> Zneg XH
        Zpos p -> Zpos (pred_double p)
        Zneg p -> Zneg (XI p)

pos_sub :: Positive -> Positive -> Z
pos_sub x y =
    case x of
        XI p ->
            case y of
                XI q -> double (pos_sub p q)
                XO q -> succ_double (pos_sub p q)
                XH -> Zpos (XO p)
        XO p ->
            case y of
                XI q -> pred_double1 (pos_sub p q)
                XO q -> double (pos_sub p q)
                XH -> Zpos (pred_double p)
        XH ->
            case y of
                XI q -> Zneg (XO q)
                XO q -> Zneg (pred_double q)
                XH -> Z0

add0 :: Z -> Z -> Z
add0 x y =
    case x of
        Z0 -> y
        Zpos x' ->
            case y of
                Z0 -> x
                Zpos y' -> Zpos (add x' y')
                Zneg y' -> pos_sub x' y'
        Zneg x' ->
            case y of
                Z0 -> x
                Zpos y' -> pos_sub y' x'
                Zneg y' -> Zneg (add x' y')

opp :: Z -> Z
opp x =
    case x of
        Z0 -> Z0
        Zpos x0 -> Zneg x0
        Zneg x0 -> Zpos x0

sub0 :: Z -> Z -> Z
sub0 m n =
    add0 m (opp n)

mul0 :: Z -> Z -> Z
mul0 x y =
    case x of
        Z0 -> Z0
        Zpos x' ->
            case y of
                Z0 -> Z0
                Zpos y' -> Zpos (mul x' y')
                Zneg y' -> Zneg (mul x' y')
        Zneg x' ->
            case y of
                Z0 -> Z0
                Zpos y' -> Zneg (mul x' y')
                Zneg y' -> Zpos (mul x' y')

compare1 :: Z -> Z -> Comparison
compare1 x y =
    case x of
        Z0 -> case y of
            Z0 -> Eq
            Zpos _ -> Lt
            Zneg _ -> Gt
        Zpos x' -> case y of
            Zpos y' -> compare x' y'
            _ -> Gt
        Zneg x' -> case y of
            Zneg y' -> compOpp (compare x' y')
            _ -> Lt

leb :: Z -> Z -> Prelude.Bool
leb x y =
    case compare1 x y of
        Gt -> Prelude.False
        _ -> Prelude.True

ltb :: Z -> Z -> Prelude.Bool
ltb x y =
    case compare1 x y of
        Lt -> Prelude.True
        _ -> Prelude.False

eqb1 :: Z -> Z -> Prelude.Bool
eqb1 x y =
    case x of
        Z0 -> case y of
            Z0 -> Prelude.True
            _ -> Prelude.False
        Zpos p -> case y of
            Zpos q -> eqb0 p q
            _ -> Prelude.False
        Zneg p -> case y of
            Zneg q -> eqb0 p q
            _ -> Prelude.False

pos_div_eucl :: Positive -> Z -> (,) Z Z
pos_div_eucl a b =
    case a of
        XI a' ->
            case pos_div_eucl a' b of
                (,) q r ->
                    let r' = add0 (mul0 (Zpos (XO XH)) r) (Zpos XH)
                     in case ltb r' b of
                            Prelude.True -> (,) (mul0 (Zpos (XO XH)) q) r'
                            Prelude.False ->
                                (,)
                                    (add0 (mul0 (Zpos (XO XH)) q) (Zpos XH))
                                    (sub0 r' b)
        XO a' ->
            case pos_div_eucl a' b of
                (,) q r ->
                    let r' = mul0 (Zpos (XO XH)) r
                     in case ltb r' b of
                            Prelude.True -> (,) (mul0 (Zpos (XO XH)) q) r'
                            Prelude.False ->
                                (,)
                                    (add0 (mul0 (Zpos (XO XH)) q) (Zpos XH))
                                    (sub0 r' b)
        XH ->
            case leb (Zpos (XO XH)) b of
                Prelude.True -> (,) Z0 (Zpos XH)
                Prelude.False -> (,) (Zpos XH) Z0

div_eucl :: Z -> Z -> (,) Z Z
div_eucl a b =
    case a of
        Z0 -> (,) Z0 Z0
        Zpos a' ->
            case b of
                Z0 -> (,) Z0 a
                Zpos _ -> pos_div_eucl a' b
                Zneg b' ->
                    case pos_div_eucl a' (Zpos b') of
                        (,) q r ->
                            case r of
                                Z0 -> (,) (opp q) Z0
                                _ -> (,) (opp (add0 q (Zpos XH))) (add0 b r)
        Zneg a' ->
            case b of
                Z0 -> (,) Z0 a
                Zpos _ ->
                    case pos_div_eucl a' b of
                        (,) q r ->
                            case r of
                                Z0 -> (,) (opp q) Z0
                                _ -> (,) (opp (add0 q (Zpos XH))) (sub0 b r)
                Zneg b' -> case pos_div_eucl a' (Zpos b') of
                    (,) q r -> (,) q (opp r)

modulo :: Z -> Z -> Z
modulo a b =
    case div_eucl a b of
        (,) _ r -> r

abs :: Z -> Z
abs z =
    case z of
        Zneg p -> Zpos p
        x -> x

gcd0 :: Z -> Z -> Z
gcd0 a b =
    case a of
        Z0 -> abs b
        Zpos a0 ->
            case b of
                Z0 -> abs a
                Zpos b0 -> Zpos (gcd a0 b0)
                Zneg b0 -> Zpos (gcd a0 b0)
        Zneg a0 ->
            case b of
                Z0 -> abs a
                Zpos b0 -> Zpos (gcd a0 b0)
                Zneg b0 -> Zpos (gcd a0 b0)

eq_dec0 :: Z -> Z -> Prelude.Bool
eq_dec0 x y =
    z_rec
        ( \x0 -> case x0 of
            Z0 -> Prelude.True
            _ -> Prelude.False
        )
        ( \p x0 ->
            case x0 of
                Zpos p0 ->
                    sumbool_rec (\_ -> Prelude.True) (\_ -> Prelude.False) (eq_dec p p0)
                _ -> Prelude.False
        )
        ( \p x0 ->
            case x0 of
                Zneg p0 ->
                    sumbool_rec (\_ -> Prelude.True) (\_ -> Prelude.False) (eq_dec p p0)
                _ -> Prelude.False
        )
        x
        y

data Decision k v d r
    = Finish r
    | Inspect
        (([]) d)
        k
        (v -> Prelude.Bool)
        (Decision k v d r)
        ( Decision
            k
            v
            d
            r
        )

type Domains k v = k -> ([]) v

replace_domain ::
    (a1 -> a1 -> Prelude.Bool) ->
    (Domains a1 a2) ->
    a1 ->
    (([]) a2) ->
    Domains a1 a2
replace_domain key_eq env k xs j =
    case key_eq j k of
        Prelude.True -> xs
        Prelude.False -> env j

on_branch ::
    (a1 -> a1 -> Prelude.Bool) ->
    (Domains a1 a2) ->
    a1 ->
    ( a2 ->
      Prelude.Bool
    ) ->
    ((Domains a1 a2) -> Prelude.Bool) ->
    Prelude.Bool
on_branch key_eq env k test check =
    case filter test (env k) of
        ([]) -> Prelude.True
        (:) x xs -> check (replace_domain key_eq env k ((:) x xs))

branches ::
    (a1 -> a1 -> Prelude.Bool) ->
    (a1 -> ([]) a2) ->
    a1 ->
    ( a2 ->
      Prelude.Bool
    ) ->
    ( Prelude.Bool ->
      (Domains a1 a2) ->
      Prelude.Bool
    ) ->
    Prelude.Bool
branches key_eq env k test check =
    case env k of
        ([]) ->
            (Prelude.&&)
                (on_branch key_eq env k test (check Prelude.True))
                ( on_branch
                    key_eq
                    env
                    k
                    (\v -> Prelude.not (test v))
                    (check Prelude.False)
                )
        (:) v l ->
            case l of
                ([]) -> check (test v) env
                (:) _ _ ->
                    (Prelude.&&)
                        (on_branch key_eq env k test (check Prelude.True))
                        ( on_branch
                            key_eq
                            env
                            k
                            (\v0 -> Prelude.not (test v0))
                            (check Prelude.False)
                        )

joint_branches ::
    (a1 -> a1 -> Prelude.Bool) ->
    (a1 -> ([]) a2) ->
    a1 ->
    ( a2 ->
      Prelude.Bool
    ) ->
    a1 ->
    (a2 -> Prelude.Bool) ->
    ( Prelude.Bool ->
      Prelude.Bool ->
      (Domains a1 a2) ->
      Prelude.Bool
    ) ->
    Prelude.Bool
joint_branches key_eq env k test j other check =
    branches
        key_eq
        env
        k
        test
        ( \a narrowed ->
            branches key_eq narrowed j other (check a)
        )

every_path ::
    (a1 -> a1 -> Prelude.Bool) ->
    (a4 -> a3 -> a4) ->
    ( Decision
        a1
        a2
        a3
        a5
    ) ->
    (a1 -> ([]) a2) ->
    a4 ->
    ( ((,) a4 a5) ->
      Prelude.Bool
    ) ->
    Prelude.Bool
every_path key_eq step t env seen check =
    case t of
        Finish value -> check ((,) seen value)
        Inspect ds k test yes no ->
            let next = fold_left step ds seen
             in branches
                    key_eq
                    env
                    k
                    test
                    ( \answer narrowed ->
                        case answer of
                            Prelude.True -> every_path key_eq step yes narrowed next check
                            Prelude.False -> every_path key_eq step no narrowed next check
                    )

compare_from ::
    (a1 -> a1 -> Prelude.Bool) ->
    (a4 -> a3 -> a4) ->
    ( Decision
        a1
        a2
        a3
        a5
    ) ->
    (Decision a1 a2 a3 a5) ->
    ( a1 ->
      ([])
        a2
    ) ->
    a4 ->
    a4 ->
    ( ((,) a4 a5) ->
      ((,) a4 a5) ->
      Prelude.Bool
    ) ->
    Prelude.Bool
compare_from key_eq step l r env xs ys equal =
    case l of
        Finish v -> every_path key_eq step r env ys (equal ((,) xs v))
        Inspect ds k test ly ln ->
            case r of
                Finish v -> every_path key_eq step l env xs (\x -> equal x ((,) ys v))
                Inspect es j other ry rn ->
                    let left = fold_left step ds xs
                     in let right = fold_left step es ys
                         in joint_branches
                                key_eq
                                env
                                k
                                test
                                j
                                other
                                ( \a b narrowed ->
                                    let rest = case b of
                                            Prelude.True -> ry
                                            Prelude.False -> rn
                                     in case a of
                                            Prelude.True ->
                                                compare_from key_eq step ly rest narrowed left right equal
                                            Prelude.False ->
                                                compare_from key_eq step ln rest narrowed left right equal
                                )

compare_paths ::
    (a1 -> a1 -> Prelude.Bool) ->
    (a4 -> a3 -> a4) ->
    ( a1 ->
      ([]) a2
    ) ->
    a4 ->
    ( ((,) a4 a5) ->
      ((,) a4 a5) ->
      Prelude.Bool
    ) ->
    (Decision a1 a2 a3 a5) ->
    ( Decision
        a1
        a2
        a3
        a5
    ) ->
    Prelude.Bool
compare_paths key_eq step env init equal l r =
    compare_from key_eq step l r env init init equal

-- | One of the eight input positions shared by the two expressions.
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

-- | A Boolean expression with ordered tests and conditional branches.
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

first_demands :: (([]) Slot) -> (([]) Slot) -> ([]) Slot
first_demands seen xs =
    case xs of
        ([]) -> ([])
        (:) i tail ->
            case in_dec slot_eq i seen of
                Prelude.True -> first_demands seen tail
                Prelude.False -> (:) i (first_demands ((:) i seen) tail)

remember_demand :: (([]) Slot) -> Slot -> ([]) Slot
remember_demand seen i =
    case in_dec slot_eq i seen of
        Prelude.True -> seen
        Prelude.False -> (:) i seen

boolean_with ::
    Tree ->
    ( Prelude.Bool ->
      Decision
        Slot
        Prelude.Bool
        Slot
        a1
    ) ->
    Decision Slot Prelude.Bool Slot a1
boolean_with t result =
    case t of
        Return v -> result v
        Ask i next ->
            Inspect
                ((:) i ([]))
                i
                (eqb Prelude.True)
                (boolean_with (next Prelude.True) result)
                (boolean_with (next Prelude.False) result)

boolean_decisions :: Tree -> Decision Slot Prelude.Bool Slot Prelude.Bool
boolean_decisions t =
    boolean_with t (\v -> Finish v)

same_result ::
    (a1 -> a1 -> Prelude.Bool) ->
    ((,) (([]) Slot) a1) ->
    ( (,)
        (([]) Slot)
        a1
    ) ->
    Prelude.Bool
same_result equal x y =
    case list_eq_dec slot_eq (fst x) (fst y) of
        Prelude.True -> equal (snd x) (snd y)
        Prelude.False -> Prelude.False

boolean_paths ::
    (a1 -> a1 -> Prelude.Bool) ->
    ( Decision
        Slot
        Prelude.Bool
        Slot
        a1
    ) ->
    (Decision Slot Prelude.Bool Slot a1) ->
    Prelude.Bool
boolean_paths equal l r =
    compare_paths
        slot_eq
        remember_demand
        ( \_ ->
            (:)
                Prelude.False
                ( (:)
                    Prelude.True
                    ([])
                )
        )
        ([])
        (same_result equal)
        l
        r

boolean_search :: Expr -> Expr -> Prelude.Bool
boolean_search l r =
    boolean_paths
        eqb
        (boolean_decisions (compile l))
        (boolean_decisions (compile r))

within_node_limit :: Prelude.Integer -> Prelude.Bool
within_node_limit count =
    (Prelude.<=)
        count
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

-- | Check whether two bounded Boolean expressions agree on the result and input demands.
equivalent :: Expr -> Expr -> Prelude.Bool
equivalent l r =
    (Prelude.&&)
        ( (Prelude.&&)
            (within_node_limit (nodes l))
            (within_node_limit (nodes r))
        )
        (boolean_search l r)

-- | A selection of certified mutants and any mutants that still need measurements.
data Plan id
    = SkipSuites (([]) id)
    | RunBaselines (([]) id) id (([]) id)

-- | Partition the selection and request baselines when a mutant needs measurement.
schedule :: (a1 -> Prelude.Bool) -> (([]) a1) -> Plan a1
schedule certified selected =
    case partition certified selected of
        (,) proven measured ->
            case measured of
                ([]) -> SkipSuites proven
                (:) first remaining -> RunBaselines proven first remaining

-- | Check for a positive count and the complete sequence of positions from one to the count.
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

-- | A tree of Boolean tests whose leaves identify opaque results.
data Choice
    = Opaque Prelude.Integer
    | Decide Expr Choice Choice

choice_decisions :: Choice -> Decision Slot Prelude.Bool Slot Prelude.Integer
choice_decisions c =
    case c of
        Opaque n -> Finish n
        Decide test yes no ->
            boolean_with
                (compile test)
                ( \b ->
                    case b of
                        Prelude.True -> choice_decisions yes
                        Prelude.False -> choice_decisions no
                )

choice_nodes :: Choice -> Prelude.Integer
choice_nodes c =
    case c of
        Opaque _ -> Prelude.succ 0
        Decide test yes no ->
            Prelude.succ
                ( (Prelude.+)
                    ((Prelude.+) (nodes test) (choice_nodes yes))
                    (choice_nodes no)
                )

-- | Check whether two bounded trees select the same leaf and demand the same inputs.
equivalent_branches :: Choice -> Choice -> Prelude.Bool
equivalent_branches l r =
    (Prelude.&&)
        ( (Prelude.&&)
            (within_node_limit (choice_nodes l))
            (within_node_limit (choice_nodes r))
        )
        (boolean_paths (Prelude.==) (choice_decisions l) (choice_decisions r))

-- | An integer expression with one argument, constants, addition, and subtraction.
data Number
    = Argument
    | Constant Z
    | Plus Number Number
    | Minus Number Number

-- | A strict or inclusive lower or upper comparison.
data Boundary
    = Less
    | AtMost
    | Greater
    | AtLeast

-- | An integer quantity or a comparison of two quantities.
data Calculation
    = Quantity Number
    | Compare Boundary Number Number

data Line0
    = Line Z Z Prelude.Bool

slope :: Line0 -> Z
slope l =
    case l of
        Line slope0 _ _ -> slope0

offset :: Line0 -> Z
offset l =
    case l of
        Line _ offset0 _ -> offset0

demanded :: Line0 -> Prelude.Bool
demanded l =
    case l of
        Line _ _ demanded0 -> demanded0

combine :: (Z -> Z -> Z) -> Line0 -> Line0 -> Line0
combine op l r =
    Line
        (op (slope l) (slope r))
        (op (offset l) (offset r))
        ((Prelude.||) (demanded l) (demanded r))

normalize :: Number -> Line0
normalize e =
    case e of
        Argument -> Line (Zpos XH) Z0 Prelude.True
        Constant n -> Line Z0 n Prelude.False
        Plus l r -> combine add0 (normalize l) (normalize r)
        Minus l r -> combine sub0 (normalize l) (normalize r)

line_eq :: Line0 -> Line0 -> Prelude.Bool
line_eq l r =
    (Prelude.&&)
        ((Prelude.&&) (eqb1 (slope l) (slope r)) (eqb1 (offset l) (offset r)))
        (eqb (demanded l) (demanded r))

no_integer_zero :: Line0 -> Prelude.Bool
no_integer_zero l =
    case eqb1 (slope l) Z0 of
        Prelude.True -> Prelude.not (eqb1 (offset l) Z0)
        Prelude.False -> Prelude.not (eqb1 (modulo (offset l) (slope l)) Z0)

difference :: Boundary -> Number -> Number -> Number
difference op l r =
    case op of
        Less -> Minus r l
        AtMost -> Minus r l
        _ -> Minus l r

inclusive :: Boundary -> Prelude.Bool
inclusive op =
    case op of
        Less -> Prelude.False
        Greater -> Prelude.False
        _ -> Prelude.True

compare_lines ::
    Boundary ->
    Number ->
    Number ->
    Boundary ->
    Number ->
    Number ->
    Prelude.Bool
compare_lines op l r op' l' r' =
    let first = normalize (difference op l r)
     in let second = normalize (difference op' l' r')
         in (Prelude.&&)
                (line_eq first second)
                ( (Prelude.||)
                    (eqb (inclusive op) (inclusive op'))
                    (no_integer_zero first)
                )

-- | Check whether two quantities or two comparisons agree for every integer argument.
integer_equivalent :: Calculation -> Calculation -> Prelude.Bool
integer_equivalent l r =
    case l of
        Quantity a ->
            case r of
                Quantity b -> line_eq (normalize a) (normalize b)
                Compare _ _ _ -> Prelude.False
        Compare op a b ->
            case r of
                Quantity _ -> Prelude.False
                Compare op' c d -> compare_lines op a b op' c d

-- | An integer expression over input slots and constants with addition and subtraction.
data Scalar
    = Bound Slot
    | Whole Z
    | Add Scalar Scalar
    | Sub Scalar Scalar

scalar_value :: (Slot -> Z) -> Scalar -> Z
scalar_value rho e =
    case e of
        Bound i -> rho i
        Whole n -> n
        Add l r -> add0 (scalar_value rho l) (scalar_value rho r)
        Sub l r -> sub0 (scalar_value rho l) (scalar_value rho r)

demands :: Scalar -> ([]) Slot
demands e =
    case e of
        Bound i -> (:) i ([])
        Whole _ -> ([])
        Add l r -> app (demands l) (demands r)
        Sub l r -> app (demands l) (demands r)

slots :: ([]) Slot
slots =
    (:) A ((:) B ((:) C ((:) D ((:) E ((:) F ((:) G ((:) H ([]))))))))

type Form = (,) Z (([]) ((,) Slot Z))

normal :: Scalar -> Form
normal e =
    (,)
        (scalar_value (\_ -> Z0) e)
        ( map
            ( \i ->
                (,)
                    i
                    ( sub0
                        ( scalar_value
                            ( \j ->
                                case slot_eq i j of
                                    Prelude.True -> Zpos XH
                                    Prelude.False -> Z0
                            )
                            e
                        )
                        (scalar_value (\_ -> Z0) e)
                    )
            )
            slots
        )

form_eq :: Form -> Form -> Prelude.Bool
form_eq x y =
    prod_rec
        ( \a b x0 ->
            case x0 of
                (,) z l ->
                    sumbool_rec
                        ( \_ ->
                            sumbool_rec
                                (\_ -> Prelude.True)
                                (\_ -> Prelude.False)
                                ( list_eq_dec
                                    ( \x1 y0 ->
                                        prod_rec
                                            ( \a0 b0 x2 ->
                                                case x2 of
                                                    (,) s z0 ->
                                                        sumbool_rec
                                                            ( \_ ->
                                                                sumbool_rec
                                                                    (\_ -> Prelude.True)
                                                                    (\_ -> Prelude.False)
                                                                    (eq_dec0 b0 z0)
                                                            )
                                                            (\_ -> Prelude.False)
                                                            (slot_eq a0 s)
                                            )
                                            x1
                                            y0
                                    )
                                    b
                                    l
                                )
                        )
                        (\_ -> Prelude.False)
                        (eq_dec0 a z)
        )
        x
        y

divisor :: (([]) ((,) Slot Z)) -> Z
divisor cs =
    fold_right (\p g -> gcd0 (snd p) g) Z0 cs

zero_possible :: Form -> Prelude.Bool
zero_possible f =
    let g = divisor (snd f)
     in case eqb1 g Z0 of
            Prelude.True -> eqb1 (fst f) Z0
            Prelude.False -> eqb1 (modulo (fst f) g) Z0

-- | One of six comparisons of two scalar expressions.
data Relation_kind
    = Below
    | Through
    | Above
    | From
    | EqualTo
    | Different

matches :: Relation_kind -> Comparison -> Prelude.Bool
matches op c =
    case op of
        Below -> case c of
            Lt -> Prelude.True
            _ -> Prelude.False
        Through -> case c of
            Gt -> Prelude.False
            _ -> Prelude.True
        Above -> case c of
            Gt -> Prelude.True
            _ -> Prelude.False
        From -> case c of
            Lt -> Prelude.False
            _ -> Prelude.True
        EqualTo -> case c of
            Eq -> Prelude.True
            _ -> Prelude.False
        Different -> case c of
            Eq -> Prelude.False
            _ -> Prelude.True

-- | A guard with comparisons, negation, and short-circuit connectives.
data Predicate
    = Truth Prelude.Bool
    | Relation Relation_kind Scalar Scalar
    | Complement Predicate
    | BothOf Predicate Predicate
    | EitherOf Predicate Predicate

-- | A tree of guards whose leaves identify destinations.
data Path
    = Destination Prelude.Integer
    | Guard Predicate Path Path

tested :: Scalar -> Scalar -> Form
tested l r =
    normal (Sub l r)

comparison_domain :: Form -> ([]) Comparison
comparison_domain k =
    case zero_possible k of
        Prelude.True -> (:) Lt ((:) Gt ((:) Eq ([])))
        Prelude.False -> (:) Lt ((:) Gt ([]))

predicate_decisions ::
    Predicate ->
    (Decision Form Comparison Slot a1) ->
    (Decision Form Comparison Slot a1) ->
    Decision
        Form
        Comparison
        Slot
        a1
predicate_decisions p yes no =
    case p of
        Truth b -> case b of
            Prelude.True -> yes
            Prelude.False -> no
        Relation op l r ->
            Inspect
                (app (demands l) (demands r))
                (tested l r)
                (matches op)
                yes
                no
        Complement q -> predicate_decisions q no yes
        BothOf l r -> predicate_decisions l (predicate_decisions r yes no) no
        EitherOf l r -> predicate_decisions l yes (predicate_decisions r yes no)

path_decisions :: Path -> Decision Form Comparison Slot Prelude.Integer
path_decisions t =
    case t of
        Destination n -> Finish n
        Guard p yes no ->
            predicate_decisions p (path_decisions yes) (path_decisions no)

-- | Check whether two guarded paths agree on the destination and input demands.
guarded_equivalent :: Path -> Path -> Prelude.Bool
guarded_equivalent l r =
    compare_paths
        form_eq
        remember_demand
        comparison_domain
        ([])
        (same_result (Prelude.==))
        (path_decisions l)
        (path_decisions r)

-- | Check that the normal forms and the order of first demands agree.
scalar_equivalent :: Scalar -> Scalar -> Prelude.Bool
scalar_equivalent l r =
    case form_eq (normal l) (normal r) of
        Prelude.True ->
            case list_eq_dec
                slot_eq
                (first_demands ([]) (demands l))
                (first_demands ([]) (demands r)) of
                Prelude.True -> Prelude.True
                Prelude.False -> Prelude.False
        Prelude.False -> Prelude.False

-- | Return the first related candidate only if its coverage matches and its result is conclusive.
representative ::
    (a1 -> Prelude.Bool) ->
    (a1 -> Prelude.Bool) ->
    ( a1 ->
      Prelude.Bool
    ) ->
    (([]) a1) ->
    Prelude.Maybe a1
representative related same_coverage conclusive candidates =
    case find related candidates of
        Prelude.Just first ->
            case (Prelude.&&) (same_coverage first) (conclusive first) of
                Prelude.True -> Prelude.Just first
                Prelude.False -> Prelude.Nothing
        Prelude.Nothing -> Prelude.Nothing
