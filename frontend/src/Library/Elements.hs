module Library.Elements
  ( -- * HTML tags
    Tag(..)
  , HtmlTag(..)
    -- * CSS classes
  , CssClass(..)
    -- * Element construction
  , el
  , elAttr
  , elClass
  , elClassAttr
    -- * Text rendering
  , txt
  , shown
    -- * Attribute types
  , Attribute
  , InputAttribute
    -- * Table headers
  , Scope(..)
  , scope
    -- * Input attributes
  , InputType(..)
  , inputType
  , size
    -- * Form controls
  , CanDisable
  , disabled
    -- * Value controls
  , HasValue
  , value
    -- * Accessibility
  , ariaLabel
    -- * Events
  , onInput
  , onClick
  , CanChange 
  , onChange 
    -- * Selection 
  , selected
    -- * SVG 
  , svg
  ) where

import Miso (View)
import Miso.String (ToMisoString(..))
import Miso qualified as Miso
import Miso.Html.Element qualified as El
import Miso.Html.Property qualified as P

import Library.Elements.Attributes
import Library.Elements.Internal (Attribute(..), unwrapAttribute, SvgAttribute, unwrapSvgAttribute)
import Library.Elements.Tags (Tag(..), HtmlTag(..), CssClass(..), SvgTag, svgTagName)

elAttr
  :: Tag tag
  -> [Attribute tag model action]
  -> [View context props model action]
  -> View context props model action
elAttr tag attrs =
  El.nodeHtml (tagName tag) (map unwrapAttribute attrs)

el
  :: Tag tag
  -> [View context props model action]
  -> View context props model action
el tag = elAttr tag []

elClass
  :: CssClass cls
  => Tag tag
  -> cls
  -> [View context props model action]
  -> View context props model action
elClass tag cls = elClassAttr tag cls []

elClassAttr
  :: CssClass cls
  => Tag tag
  -> cls
  -> [Attribute tag model action]
  -> [View context props model action]
  -> View context props model action
elClassAttr tag cls attrs =
  elAttr tag (Attribute (P.class_ (className cls)) : attrs)

shown :: Show str => str -> Miso.View context props model action
shown = Miso.text . Miso.ms . show

txt :: ToMisoString str => str -> Miso.View context props model action
txt = Miso.text . Miso.ms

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
