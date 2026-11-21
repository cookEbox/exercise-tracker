{-# LANGUAGE InstanceSigs #-}
module Library.Elements
  ( Tag(..)
  , HtmlTag(..)
  , CssClass(..)
  , elAttr 
  , el
  , elClass
  ) where

import Miso (Attribute, View, MisoString)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P

class HtmlTag a where
  tagName :: a -> MisoString

class CssClass a where
  className :: a -> MisoString

data Tag
  = BODY | MAIN | DIV | H1 | P | BUTTON | STRONG
  deriving (Eq, Show)

instance HtmlTag Tag where
  tagName :: Tag -> MisoString
  tagName BODY   = "body"
  tagName MAIN   = "main"
  tagName DIV    = "div"
  tagName H1     = "h1"
  tagName P      = "p"
  tagName BUTTON = "button"
  tagName STRONG = "strong"

elAttr
  :: HtmlTag tag
  => tag
  -> [Attribute model action]
  -> [View context props model action]
  -> View context props model action
elAttr tag = H.nodeHtml (tagName tag)

el
  :: HtmlTag tag
  => tag
  -> [View context props model action]
  -> View context props model action
el tag = elAttr tag []

elClass
  :: (HtmlTag tag, CssClass cls)
  => tag
  -> cls
  -> [View context props model action]
  -> View context props model action
elClass tag cls =
  elAttr tag [P.class_ (className cls)]
