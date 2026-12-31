{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module Raylibs (
    Color2 (..),
    Rect (..),
    fromColor2,
    toColor2
) where
import Data.Word
import Raylib.Types
import GHC.Generics
import Data.Functor.Const
import Game
import Raylib.Core.Shapes
import MathTreeJ
import Raylib.Util.Colors

data Color2 a = Color2 { r :: Word8, g :: Word8, b :: Word8, o :: Word8, e :: a }

data Rect = 
    Rect { 
        xpos :: Double,
        ypos :: Double,
        width :: Double,
        height :: Double } deriving (Generic)

instance Ease Rect [Double] where
    ease (x:y:w:h:_) = Rect x y w h 
    ease _ = Rect 0 0 0 0
    fromEase (Rect x y w h) = [x,y,w,h]


------- HELPERS FOR DATATYPES -------

fromColor2 :: Color2 a -> Color 
fromColor2 (Color2 r2 g2 b2 o2 _) = (Color r2 g2 b2 o2)

toColor2 :: a -> Color -> Color2 a
toColor2 x (Color r2 g2 b2 o2) = (Color2 r2 g2 b2 o2 x)

------------ TRANSFORM -----------------

instance Add Rect where
    inv (Rect x y w h) = Rect (-x) (-y) (-w) (-h)

instance WeakMultiply Rect where
    wtimes (Rect x y w h) (Rect x2 y2 w2 h2) = Rect (x*x2) (y*y2) (w*w2) (h*h2)
    wzero = Rect 0 0 0 0
    wone = Rect 1 1 1 1
    invMW (Rect x y w h) = Rect (1/x) (1/y) (1/w) (1/h)

instance Multiply Rect where

--------------- RENDER INSTANCES -----------------------

instance Render (Const Rect) where
    render (Const (Rect x y w h)) = 
        drawRectangle  (round x) (round y) (round w) (round h) white

instance Render (Const (Color2 Rect)) where
    render (Const (Color2 r4 g4 b4 o4 (Rect x y w h))) =
        drawRectangle (round x) (round y) (round w) (round h) (Color r4 g4 b4 o4)


----------------- MONOID ---------------------

instance Semigroup a => Semigroup (Color2 a) where
    (Color2 rr gg bb2 oo a ) <> (Color2 r2 g2 b2 o2 a2) = 
        Color2 (comb rr r2) (comb gg g2) (comb bb2 b2) (comb oo o2) (a <> a2)
        where
            comb aa bn = abs ((aa + bn) - 255)

instance Monoid a => Monoid (Color2 a) where
    mempty = Color2 255 255 255 255 mempty

instance Semigroup (Rect) where
    (<>) :: Rect -> Rect -> Rect
    (Rect x y w h) <> (Rect x2 y2 w2 h2) = 
        Rect (x+x2) (y+y2) (w+w2) (h+h2)

instance Monoid Rect where
    mempty = Rect 0 0 0 0