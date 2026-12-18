{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE GADTs         #-}
{-# LANGUAGE KindSignatures #-}

module Library.SVG.Tags
  ( SvgTagName(..)
  , SvgTag(..)
  , svgTagName
  ) where

import Miso (MisoString)

data SvgTagName
  = SvgTag
  | SvgCircleTag
  | SvgEllipseTag
  | SvgPathTag

data SvgTag (tag :: SvgTagName) where
  SVG     :: SvgTag 'SvgTag
  CIRCLE  :: SvgTag 'SvgCircleTag
  ELLIPSE :: SvgTag 'SvgEllipseTag
  PATH    :: SvgTag 'SvgPathTag

svgTagName :: SvgTag tag -> MisoString
svgTagName SVG     = "svg"
svgTagName CIRCLE  = "circle"
svgTagName ELLIPSE = "ellipse"
svgTagName PATH    = "path"
