module Library.CSS.Selectors
  ( Selector
  , PseudoClass(..)
  , (<:)
  , tagSelector
  , classSelector
  , classTagSelector
  , selectorRule
  , tagRule
  , classRule
  ) where

import Miso.CSS    (Style, Styles)
import Miso.CSS    qualified as Base
import Miso.String (MisoString)

import Library.HTML.Tags (HtmlTag(..), CssClass(..))

newtype Selector = Selector MisoString
  deriving (Eq, Show)

data PseudoClass
  = Focus
  | FocusVisible
  | Hover
  | Disabled
  | Enabled
  | OnlyChild 
  | Has Selector
  deriving (Eq, Show)

pseudoName :: PseudoClass -> MisoString
pseudoName Focus                     = "focus"
pseudoName FocusVisible              = "focus-visible"
pseudoName Hover                     = "hover"
pseudoName Disabled                  = "disabled"
pseudoName Enabled                   = "enabled"
pseudoName OnlyChild                 = "only-child"
pseudoName (Has (Selector selector)) = "has(" <> selector <> ")"

infixl 7 <:

(<:) :: Selector -> PseudoClass -> Selector
Selector name <: pseudo = Selector (name <> ":" <> pseudoName pseudo)

tagSelector :: HtmlTag tag => tag -> Selector
tagSelector = Selector . tagName

classSelector :: CssClass cls => cls -> Selector
classSelector = Selector . ("." <>) . className

classTagSelector
  :: (CssClass cls, HtmlTag tag)
  => cls
  -> tag
  -> Selector
classTagSelector cls tag =
  Selector ("." <> className cls <> " " <> tagName tag)

selectorRule :: Selector -> [Style] -> Styles
selectorRule (Selector name) = Base.selector_ name

tagRule :: HtmlTag tag => tag -> [Style] -> Styles
tagRule = selectorRule . tagSelector

classRule :: CssClass cls => cls -> [Style] -> Styles
classRule = selectorRule . classSelector
