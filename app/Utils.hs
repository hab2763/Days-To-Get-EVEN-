{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE InstanceSigs #-}

{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Utils  (
    tV,
    (>??),
    nd,
    toSumList,
    sumFrom,
    sElemIndex,
    sSelect,
    applyV,
    applyVM,
    modifyV,
    combi1V,
    combineV,
    Time (..),
    getVal,
    getTime,
    incTime,
    decTime,
    setTime,
    addTime,
    subTime,
    mulTime,
    tvs,
    cV,
    mV,
    apV,
    (+%),
    (-%),
    (**%),
    type (**)
)
where

import Data.Vector as Vec hiding (cons)
import Data.Sum as FSum
import Data.Vector.Mutable as VecM
import Control.Monad.ST
import Control.Applicative
import GHC.TypeNats
import Data.Kind
import Data.Proxy

tvs :: InjectAll fs fs a => HList fs a -> Vector (Sum fs a)
tvs x = tV $ toSumList x

tV :: [a] -> Vector a
tV = Vec.fromList

-- 1. Lightweight HList to hold raw values in O(1) per cons (no `weaken`)
data HList (fs :: [Type -> Type]) a where
  HNil  :: HList '[] a
  HCons :: f a -> HList fs a -> HList (f ': fs) a

-- 2. Keep your exact operator syntax and typeclass structure
class Poop a b where
  type Work a b :: Type
  (>??) :: a -> b -> Work a b

infixr 5 >??

instance Poop (f a) (HList fs a) where
  type Work (f a) (HList fs a) = HList (f ': fs) a
  (>??) = HCons

nd :: f a -> HList '[f] a
nd x = HCons x HNil

-- 3. Convert HList to [Sum e a] in a single O(n) pass
-- Each element resolves its exact final index in `e` at compile time via `f :< e`
class InjectAll (fs :: [Type -> Type]) (e :: [Type -> Type]) a where
  injectAll :: HList fs a -> [Sum e a]

instance InjectAll '[] e a where
  injectAll HNil = []

instance (f :< e, InjectAll fs e a) => InjectAll (f ': fs) e a where
  injectAll (HCons x xs) = inject @f x : injectAll xs

-- Helper to materialize the list with automatic type inference
toSumList :: InjectAll fs fs a => HList fs a -> [Sum fs a]
toSumList = injectAll
{-
-- 4. Usage
koo = toSumList $
  (Left "ss" :: Either String Int)
  >?? Identity @Int 4
  >?? nd (Just @Int 2)-}

sumFrom :: forall t s x f. (t :< s) => f (Sum s x) -> Sum s x
sumFrom _ = inject @t undefined

sElemIndex :: forall t f s x. (t :< s) => f (Sum s x) -> Int
sElemIndex k = FSum.elemIndex $ sumFrom @t k

sSelect :: forall t s x. (t :< s) => Vector (Sum s x) -> (t x)
sSelect v = (\p -> case p of Just k -> k ; _ -> undefined) $ project @t $ v ! sElemIndex @t v

applyV :: forall a e v. (a :< e) => (a v -> a v) -> Vector (Sum e v) -> a v
applyV f vec = f (sSelect @a vec)

applyVM :: forall a f e v. Alternative f => (a :< e) => (a v -> f (a v)) -> Vector (Sum e v) -> f (a v)
applyVM f vec = f (sSelect @a vec)

modifyV :: forall k e v. (k :< e) => (k v -> k v) -> Vector (Sum e v) -> Vector (Sum e v)
modifyV f vec = runST $ do
    x <- thaw vec
    VecM.write x (sElemIndex @k vec)  (inject @k $ applyV f vec)
    freeze x

cV :: KnownNat (ElemIndex k e) => (k v -> r) -> Vector (Sum e v) -> r
cV d vec = combi1V d vec
mV :: KnownNat (ElemIndex k e) => (k v -> k v) -> Vector (Sum e v) -> Vector (Sum e v)
mV d vec = modifyV d vec
apV :: KnownNat (ElemIndex a e) => (a v -> a v) -> Vector (Sum e v) -> a v
apV d vec = applyV d vec

combi1V :: forall k r e v. (k :< e) => (k v -> r) -> Vector (Sum e v) -> r
combi1V f vec =
    f (sSelect @k vec)

combineV :: forall k l r e v. (k :< e, l :< e) => (k v -> l v -> r) -> Vector (Sum e v) -> r
combineV f vec =
    f (sSelect @k vec) (sSelect @l vec)

data Time (p :: Natural) (k :: Bool) :: Type -> Type where
    Time :: x -> Time p k x

instance Functor (Time p b) where
    fmap f (Time x) = Time (f x)

instance Applicative (Time p b) where
    pure x = Time x
    (Time f) <*> (Time y) = Time (f y)

instance Monad (Time p b) where
    (Time x) >>= f = f x

instance Foldable (Time p b) where
    foldr f k (Time x) = f x k
    foldl f k (Time x) = f k x

instance (Traversable (Time p b)) where
    sequenceA (Time x) = fmap Time x

type family (a :: Nat) ** (b :: Nat) where
    a ** 0 = 0
    0 ** a = 0
    a ** b = a + (a ** (b-1))

getVal :: Time p b x -> x
getVal (Time x) = x

getTime :: forall p b x. KnownNat p => Time p b x -> Natural
getTime _ = natVal (Proxy :: Proxy p)

incTime :: forall p b x. Time p b x -> Time (p+1) b x
incTime (Time x) = Time x

decTime :: forall p b x. (0 <= p) => Time p b x -> Time (p-1) b x
decTime (Time x) = Time x

setTime :: forall t p b x.  Time p b x -> Time t b x
setTime (Time x) = Time x

addTime :: Time p b x -> Time p2 b y -> (x -> y -> z) -> Time (p+p2) b z
addTime (Time x) (Time y) f = Time (x `f` y)

subTime :: (p2 <= p) => Time p b x -> Time p2 b y -> (x -> y -> z) ->  Time (p-p2) b z
subTime (Time x) (Time y) f = Time (x `f` y)

mulTime :: Time p b x -> Time p2 b y -> (x -> y -> z) -> Time (p**p2) b z
mulTime (Time x) (Time y) f = Time (x `f` y)

(+%) :: Time p b t1 -> Time p2 b t2 -> (t1 -> t2 -> z) -> Time (p + p2) b z
(x +% y) z = addTime x y z

(-%) ::(p2 <= p) => Time p b x -> Time p2 b y -> (x -> y -> z) ->  Time (p-p2) b z
(x -% y) z = subTime x y z

(**%) :: Time p b t1 -> Time p2 b t2 -> (t1 -> t2 -> z) -> Time (p ** p2) b z
(x **% y) z = mulTime x y z