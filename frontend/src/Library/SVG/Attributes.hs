{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures    #-}
{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE DeriveFoldable     #-}

module Library.SVG.Attributes
  ( SvgAttribute
  , Paint(..)
  , HasCentre
  , cx, cy, r, rx, ry
  , width, height, viewBox
  , fill, stroke, strokeWidth
  , d
  ) where

import Miso (MisoString, toMisoString)
import Miso.String qualified as MS
import Miso.Html.Property qualified as P
import Miso.Svg.Property qualified as SP

import Data.Foldable (Foldable(toList))

import Library.Elements.Internal (SvgAttribute (SvgAttribute))
import Library.Elements.Tags (SvgTagName(..))
import Library.SVG.Path (SvgPath, renderSvgPath)

data Four a = Four a a a a deriving (Functor, Foldable)

unFour :: Show a => Four a -> String
unFour = unwords . toList . fmap show

data Paint
  = NoPaint
  | CurrentColour
  deriving (Show, Eq)

renderPaint :: Paint -> MisoString
renderPaint NoPaint = MS.pack "none"
renderPaint CurrentColour = MS.pack "currentColor"

class HasCentre (tag :: SvgTagName)

instance HasCentre 'SvgCircleTag
instance HasCentre 'SvgEllipseTag

cx :: HasCentre tag => Double -> SvgAttribute tag model action
cx = SvgAttribute . SP.cx_ . toMisoString
cy :: HasCentre tag => Double -> SvgAttribute tag model action
cy = SvgAttribute . SP.cy_ . toMisoString

r :: Double -> SvgAttribute SvgCircleTag model action
r = SvgAttribute . SP.r_ . toMisoString

rx :: Double -> SvgAttribute SvgEllipseTag model action
rx = SvgAttribute . SP.rx_ . toMisoString

ry :: Double -> SvgAttribute SvgEllipseTag model action
ry = SvgAttribute . SP.ry_ . toMisoString

width :: Double -> SvgAttribute SvgTag model action
width = SvgAttribute . P.width_ . toMisoString

height :: Double -> SvgAttribute SvgTag model action
height = SvgAttribute . P.height_ . toMisoString

viewBox :: Double -> Double -> Double -> Double -> SvgAttribute SvgTag model action
viewBox n1 n2 n3 n4 = SvgAttribute . SP.viewBox_ . toMisoString . unFour $ Four n1 n2 n3 n4

fill :: Paint -> SvgAttribute tag model action
fill = SvgAttribute . SP.fill_ . renderPaint

stroke :: Paint -> SvgAttribute tag model action
stroke = SvgAttribute . SP.stroke_ . renderPaint

strokeWidth :: Double -> SvgAttribute tag model action
strokeWidth = SvgAttribute . SP.strokeWidth_ . toMisoString

d :: SvgPath -> SvgAttribute 'SvgPathTag model action
d = SvgAttribute . SP.d_ . renderSvgPath
