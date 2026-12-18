module Library.SVG
  ( SvgTagName(..)
  , SvgTag(..)
  , SvgAttribute
  , svg
  , Paint(..)
  , cx, cy, r, rx, ry
  , width, height, viewBox
  , fill, stroke, strokeWidth
  , ArcFlag(..)
  , SvgPathCommand(..)
  , SvgPathComponents(..)
  , SvgPathComponent
  , SvgPath
  , renderSvgPath
  , d
  ) where

import Miso (View)
import Miso qualified as Miso

import Library.Elements.Internal (unwrapSvgAttribute)
import Library.Elements.Tags (SvgTagName(..), SvgTag(..), svgTagName)
import Library.SVG.Attributes
  ( SvgAttribute
  , Paint(..)
  , cx, cy, r, rx, ry
  , width, height, viewBox
  , fill, stroke, strokeWidth
  , d
  )
import Library.SVG.Path
  ( ArcFlag(..)
  , SvgPathCommand(..)
  , SvgPathComponents(..)
  , SvgPathComponent
  , SvgPath
  , renderSvgPath
  )

nodeSvg
  :: Miso.MisoString
  -> [Miso.Attribute model action]
  -> [View context props model action]
  -> View context props model action
nodeSvg = Miso.node Miso.SVG

svg
  :: SvgTag tag
  -> [SvgAttribute tag model action]
  -> [View context props model action]
  -> View context props model action
svg tag attrs =
  nodeSvg (svgTagName tag) (map unwrapSvgAttribute attrs)
