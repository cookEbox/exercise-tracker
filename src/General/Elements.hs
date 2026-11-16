module General.Elements
  ( Tag(..)
  , CssClass(..)
  , el_
  , elAttr_
  , elClass_
  , classRule
  ) where

import Miso (Attribute, View, MisoString)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P
import qualified Miso.CSS as CSS

data Tag
  = MAIN | DIV | H1 | P | BUTTON | STRONG
  deriving (Eq, Show)

tagName :: Tag -> MisoString
tagName MAIN   = "main"
tagName DIV    = "div"
tagName H1     = "h1"
tagName P      = "p"
tagName BUTTON = "button"
tagName STRONG = "strong"

data CssClass
  = AppClass
  | CounterClass
  | BodyClass
  | ButtonClass
  deriving (Eq, Show)

className :: CssClass -> MisoString
className AppClass     = "app"
className CounterClass = "counter"
className BodyClass    = "body"
className ButtonClass  = "button"

elAttr_
  :: Tag
  -> [Attribute model action]
  -> [View context props model action]
  -> View context props model action
elAttr_ tag = H.nodeHtml (tagName tag)

el_
  :: Tag
  -> [View context props model action]
  -> View context props model action
el_ tag = elAttr_ tag []

elClass_
  :: Tag
  -> CssClass
  -> [View context props model action]
  -> View context props model action
elClass_ tag cls =
  elAttr_ tag [P.class_ (className cls)]

classRule :: CssClass -> [CSS.Style] -> CSS.Styles
classRule cls =
  CSS.selector_ ("." <> className cls)
