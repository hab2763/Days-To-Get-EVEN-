{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
module Main where
import Control.Monad.Trans.RWS.CPS as RWS
import Utils
import Game
import Data.Functor.Const
import qualified Data.Vector as Vec
import Data.Sum as Sum
import Data.Row as Row
import Raylibs

kk :: Rec ("render" .== Rect)
kk = 
    #render .== (ease @Rect [1,2,3,4])

pppp = tvs $ nd (Const @_ @() kk)

kkk :: Vec.Vector (Sum e v) -> Vec.Vector (Sum e v)
kkk x = fmap id x
hate = pppp `eqls` do
    (_,_) <- ask
    return ()

mx = loopGame (1,pppp) pppp ghame ghame
    where
        hates = hate
        ghame =  hates
        
main = renderGame @Raylib 800 600 60 mx