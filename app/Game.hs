{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
module Game (
    edit,
    editC,
    eqls,
    modifyVC,
    runGame,
    loopGame,
    render,
    for,
    before,
    every,
    everyZ,
    renderGame,
    makesF,
    ifcond,
    ifcondt,
    ifcondx,
    forV,
    beforeV,
    everyV,
    everyVZ,
    ifcondV,
    ifcondxV,
    editCo,
    ease,
    fromEase,
    Raylib,
    Either2 (..),
    Render,
    NoShow (..),
    GState,
    GStateV,
    Ease,
) where
import Data.Functor.Compose
import Data.Monoid
import Control.Monad.Trans.RWS.CPS
import Raylib.Core.Text
import Raylib.Util.Colors
import MyLib
import Data.Maybe
import GHC.IO
import Data.Bifunctor
import Raylib.Core
import qualified Data.Vector as Vec
import Data.Sum
import Data.Functor.Const
import Data.Bifunctor.Flip
import qualified Control.Monad.Trans.RWS.CPS as RWS
import MathTreeJ
import Control.Monad
import Stream
import Utils
import GHC.TypeLits
import Data.Sum as Sum
import Data.Row as Row

---------------------------------------------
---- CUSTOM DATATYPES
---------------------------------------------

newtype Either2 b a = Either2 { runEither2 :: Either a b }
    deriving (Functor) via (Flip Either b)
    deriving (Eq,Ord,Show) via (Flip Either b a)
newtype NoShow f a = NoShow { runNo :: f } 
    deriving (Functor,Applicative,Foldable) via (Const f)
    deriving (Eq,Show,Ord) via (Const f a)

-------------------------------------------------------------
----  CONVINIENT
-------------------------------------------------------------

class Ease b2 a2 | b2 -> a2 where
    -- ease.fromEase = id
    -- fromEase.ease = id
    ease :: a2 -> b2
    fromEase :: b2 -> a2

-------------------------------------------------------------------
---- RENDER CLASS (FOR RENDERING GAME OBJECTS)
-------------------------------------------------------------------

class Render f where
    render :: f a -> IO ()

instance Apply Render f => Render (Data.Sum.Sum f) where
    render x = apply @Render render x

instance (Foldable f, Render g) => Render (Compose f g) where
    render (Compose k) = foldr (\x y -> render x >> y) (return ()) k

instance Render f => Render (Either (f a)) where
    render (Left x) = render x
    render _ = return ()

instance Render f => Render (Either2 (f a)) where
    render (Either2 (Left _)) = return ()
    render (Either2 (Right x)) = render x

instance Render (NoShow f) where
    render _ = return ()
    
instance Render Maybe where
    render (Just _) = drawText "Just" 100 100 20 lightGray
    render Nothing  = drawText "Nothing" 100 100 20 lightGray

instance Render (Const String) where
    render (Const x) = drawText x 100 100 20 lightGray

instance (Render (Const a), r .! "render" ~ a) => Render (Const (Rec r)) where
    render (Const r2) = (render (Const (r2 .! #render)))

-------------------------------------------------
----- HELPER UTILITIES
-------------------------------------------------

-------- TIMING UTILITIES ---------------

for :: (Applicative f, Ord a, Num a) => a -> a -> (t -> t) -> f (Compose ((->) (a, b)) Maybe (Endo t))
for tk x f =  pure $ makeF (\(t,_) -> if abs (t-tk) < x then Just f else Nothing)

forV :: (Applicative f, Ord a, Num a,  KnownNat(ElemIndex k e)) => a -> a -> (k v -> k v) -> f (Compose ((->) (a, b)) Maybe (Endo (Vec.Vector (Data.Sum.Sum e v))))
forV tk x f = for tk x (modifyV f)

beforeV :: (Applicative f, KnownNat (ElemIndex k e)) => (t -> Bool) -> (k v -> k v) -> f (Compose         ((->) (a, t)) Maybe (Endo (Vec.Vector (Data.Sum.Sum e v))))
beforeV cond f = before cond (modifyV f)

everyV :: (Integral a, Monad m, KnownNat (ElemIndex k1 e),  KnownNat (ElemIndex k2 e)) => a -> a -> (k1 v -> k1 v) -> (k2 v -> k2 v) -> RWST r w (Vec.Vector (Data.Sum.Sum e v)) m ()
everyV gT t f g2 = every gT t (modifyV f) (modifyV g2)

everyVZ :: (Integral a, Monad m, KnownNat (ElemIndex k1 e),  KnownNat (ElemIndex k2 e)) => a -> a -> (k1 v -> k1 v) -> (k2 v -> k2 v) -> RWST r w (Vec.Vector (Data.Sum.Sum e v)) m ()
everyVZ gT t f g2 = everyZ gT t (modifyV f) (modifyV g2)

ifcondV :: (Num t, KnownNat (ElemIndex k1 e), KnownNat (ElemIndex k2 e)) => (t -> t -> k1 v -> k1 v) -> (k2 v -> Bool) -> (t -> Bool) -> t -> ListF      (DComp         (t, Vec.Vector (Data.Sum.Sum e v)) (Vec.Vector (Data.Sum.Sum e v)))
ifcondV f cx ct t = ifcond (\t3 t2 -> (modifyV (f t3 t2))) (cV cx) ct t

ifcondxV :: (Num b, KnownNat (ElemIndex k1 e), KnownNat (ElemIndex k2 e)) => (b -> b -> k1 v -> k1 v) -> (k2 v -> Bool) -> b -> ListF      (DComp         (b, Vec.Vector (Data.Sum.Sum e v)) (Vec.Vector (Data.Sum.Sum e v)))
ifcondxV f cx t = ifcondV f cx (const True) t

before :: Applicative f => (b -> Bool) -> (t2 -> t2) -> f (Compose ((->) (a, b)) Maybe (Endo t2))
before cond f =  pure $ makeF (\(_,x) -> if not (cond x) then Just f else Nothing)

every :: (Integral a, Monad m) => a -> a -> (t -> t) -> (t -> t) -> RWST r w t m ()
every globalT t f g2 = if (t %% globalT) then RWS.modify f else RWS.modify g2

everyZ :: (Integral a, Monad m) => a -> a -> (t -> t) -> (t -> t) -> RWST r w t m ()
everyZ globalT t f g2 = if (t %%* globalT) then RWS.modify f else RWS.modify g2

----------- HELPERS FOR MODIFYING GAMESTATE ----------------------

modifyVC :: (Const k :< e) => (k -> k) -> Vec.Vector (Sum.Sum e v) -> Vec.Vector (Sum.Sum e v)
modifyVC f s = modifyV (first @Const f) s

edit :: (k :< e) => (k v -> k v) -> GState  x (Vec.Vector (Data.Sum.Sum e v)) 
edit func = modify $ modifyV func

editC :: ((Const a) :< e) => (a -> a) -> GState x (Vec.Vector (Sum.Sum e v))
editC func = modify $ modifyV (first @Const func)

editCo :: (Compose f g :< e, Functor f) => (f (g a) -> f (g a)) -> GState x (Vec.Vector (Sum.Sum e a))
editCo func = edit (\(Compose x) -> Compose $ func x)    

--------------- HELPERS FOR MAKING 'COMMANDS' ---------------------------

makesF :: (t -> (t,x) -> Maybe (x -> x)) -> t -> ListF (DComp (t,x) x)
makesF f k = (\p -> pure $ makeF2 (f p)) k

ifcond :: Num t => (t -> t -> (x -> x)) -> (x -> Bool) -> (t -> Bool) -> t -> ListF (DComp (t,x) x)
ifcond f2 cx ct t = 
    makesF (\lt (t2,x) -> ((not $ cx x) ?: ((not $ ct (t2-lt)) ?: (Just $ f2 lt t2) $ Nothing) $ Nothing)) t

ifcondt :: Num b => (b -> b -> (t -> t)) -> (b -> Bool) -> b -> ListF (DComp (b, t) t)
ifcondt f2 ct t = ifcond f2 (const True) ct t

ifcondx :: Num t => (t -> t -> (b -> b)) -> (b -> Bool) -> t -> ListF (DComp (t, b) b)
ifcondx f2 cx t = ifcond f2 cx (const True) t

---------------------------------------------------------------------
------------ GAME RENDERING UTILITIES & UNEXPORTED STUFF
---------------------------------------------------------------------

type DayComp t f x = Compose ((->) t) f (Endo x)
type DComp t x = DayComp t Maybe x
type GState t x = RWST t (ListF (DComp t x)) x IO ()
type GStateV t e v = GState t (Vec.Vector (Sum.Sum e v))
data Raylib

eqls :: a -> GState (Int, a) a -> GState (Int, a) a
_ `eqls` b2 = b2

makeF :: Functor f => (t -> f (x -> x)) -> DayComp t f x
makeF f = Compose (\t -> (\x -> Endo x) <$> f t)

makeF2 :: (t -> Maybe (x -> x)) -> DComp t x
makeF2 f = Compose (\t -> (\x -> Endo x) <$> f t)

runActions :: Functor f => p -> k -> Compose ((->) p) f (Endo k) -> f k
runActions x y f = fmap (\g2 -> appEndo g2 y) $ (getCompose f) x

runActionsF :: Functor f => p -> k -> (Compose ((->) p) f (Endo k), b) -> f k
runActionsF x y = runActions x y . fst

runGame :: t -> x -> GState t x -> IO (x, (ListF (DComp t x)))
runGame timev v game = 
        (fmap (\(value,f) -> 
            (conv1 timev value f, conv2 timev f)) $ execRWST game timev v)
            where 
                conv1 t x y = fromJust $ runActionsF t x (mapBuild y)
                conv2 t x = fromJust $ (getCompose $ snd (mapBuild x)) t

setGame :: (Monoid w, Monad m) => w -> RWST r w s m b -> RWST r w s m b
setGame x k = do { _ <- tell x; return ()}  >> k

loopGame :: Num t1 => 
    (t1,t11) -> 
    t2 -> 
    RWST (t1,t11) (ListF (DComp (t1,t11) t2)) t2 IO () -> 
    RWST (t1,t11) (ListF (DComp (t1,t11) t2)) t2 IO () -> 
    IO [t2] 
loopGame p k x og  = 
    do 
        gameStt <- runGame p k (setGame (pure $ makeF (\_ -> Just id)) x)
        gameStt2 <- (runGame p k (setGame (pure $ makeF (\_ -> Just id)) og))
        fstss <- pure $ fst gameStt
        sndss <- pure $ snd gameStt2
        kkk <- pure $ fstss 
        laez <- unsafeInterleaveIO  (loopGame (first (+1) p) fstss (setGame sndss x) og)
        return (kkk : laez) 

class GameRender g where
    renderGame :: (Apply Render fs, Foldable t) => Int -> Int -> Int -> IO (t (Vec.Vector (Data.Sum.Sum fs a2))) -> IO ()
    renderGameObjects :: (Apply Render fs) => Int -> Vec.Vector (Data.Sum.Sum fs a2) -> IO ()

instance GameRender Raylib where
    renderGame w h fps p2 = do
        p <- initWindow w h "YE"
        join $ 
            do
                fmap (Prelude.foldr (runThing p) (return ())) p2
        where
            runThing p x y = do
                xx <- windowShouldClose
                case xx of
                    False -> do
                        setTargetFPS fps
                        renderGameObjects @Raylib 0 x
                        y
                    True  -> closeWindow (Just p) >> return ()

    renderGameObjects :: (Apply Render fs) => Int -> Vec.Vector (Data.Sum.Sum fs a2) -> IO ()
    renderGameObjects _ x2 = do
        beginDrawing
        Vec.foldr (\x y -> (apply @Render render x) >> y) (return ()) x2
        clearBackground black
        endDrawing

