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
import Raylib.Core
import Control.Monad
import Utils
import Game
import Control.Monad.Trans
import Raylib.Types
import Data.Functor.Const
import Control.Monad.Trans.Iter
import Data.Functor.Identity
import Control.Applicative
import Data.List
import Raylib.Util.Colors
import MyLib
import Data.Bifunctor
import Optics

pppp = tvs $ nd (Const (Rect 10 10 100 300 white))

mixd :: Rect -> Rect
mixd r = r & #width %~ (+1)


hate = pppp `eqls` do
    (_,_) <- ask
    return ()
mx = loopGame (1,pppp) pppp ghame ghame
    where
        hates = hate
        ghame =  hates
main = renderGame 800 600 60 mx