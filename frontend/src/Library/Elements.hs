{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE GADTs           #-}
{-# LANGUAGE KindSignatures  #-}
{-# LANGUAGE InstanceSigs    #-}
{-# LANGUAGE RoleAnnotations #-}

module Library.Elements
  ( Tag(..)
  , HtmlTag(..)
  , CssClass(..)
  , Attribute
  , InputAttribute
  , CanDisable
  , Scope(..)
  , scope
  , InputType(..)
  , inputType
  , unsafeAttributes
  , ariaLabel
  , el
  , elAttr 
  , elClass
  , elClassAttr
  , txt 
  , shown
  , disabled
  , size
  , value
  , onInput
  , onClick
  ) where

import Miso          (View, MisoString)
import Miso.String   (ToMisoString(..), pack, unpack)
import Miso.Property (boolProp)

import Miso               qualified as Miso
import Miso.Html.Element  qualified as El
import Miso.Html.Event    qualified as Ev
import Miso.Html.Property qualified as P

type role Attribute nominal nominal nominal

newtype Attribute (tag :: TagName) model action =
  Attribute (Miso.Attribute model action)

type InputAttribute model action =
  Attribute 'InputTag model action

class HtmlTag a where
  tagName :: a -> MisoString

class CssClass a where
  className :: a -> MisoString

data TagName
  = BodyTag
  | MainTag
  | DivTag
  | Heading1Tag
  | Heading2Tag
  | ParagraphTag
  | ButtonTag
  | StrongTag
  | TextareaTag
  | InputTag
  | LabelTag
  | TableTag
  | TableHeadTag
  | TableBodyTag
  | RowTag
  | HeaderCellTag
  | TableCellTag

data Tag (tag :: TagName) where
  BODY     :: Tag 'BodyTag
  MAIN     :: Tag 'MainTag
  DIV      :: Tag 'DivTag
  H1       :: Tag 'Heading1Tag
  H2       :: Tag 'Heading2Tag
  P        :: Tag 'ParagraphTag
  BUTTON   :: Tag 'ButtonTag
  STRONG   :: Tag 'StrongTag
  TEXTAREA :: Tag 'TextareaTag
  INPUT    :: Tag 'InputTag
  LABEL    :: Tag 'LabelTag
  TABLE    :: Tag 'TableTag
  THEAD    :: Tag 'TableHeadTag
  TBODY    :: Tag 'TableBodyTag
  TR       :: Tag 'RowTag
  TH       :: Tag 'HeaderCellTag
  TD       :: Tag 'TableCellTag

instance HtmlTag (Tag tag) where
  tagName :: Tag tag -> MisoString
  tagName BODY     = "body"
  tagName MAIN     = "main"
  tagName DIV      = "div"
  tagName H1       = "h1"
  tagName H2       = "h2"
  tagName P        = "p"
  tagName BUTTON   = "button"
  tagName STRONG   = "strong"
  tagName TEXTAREA = "textarea"
  tagName INPUT    = "input"
  tagName LABEL    = "label"
  tagName TABLE    = "table"
  tagName THEAD    = "thead"
  tagName TBODY    = "tbody"
  tagName TR       = "tr"
  tagName TH       = "th"
  tagName TD       = "td"

class CanDisable (tag :: TagName)

instance CanDisable 'InputTag
instance CanDisable 'ButtonTag
instance CanDisable 'TextareaTag

data Scope
  = ColumnScope
  | RowScope
  | ColumnGroupScope
  | RowGroupScope
  deriving (Eq, Show)

scope :: Scope -> Attribute 'HeaderCellTag model action
scope val = Attribute $ P.scope_ $ case val of
  ColumnScope      -> "col"
  RowScope         -> "row"
  ColumnGroupScope -> "colgroup"
  RowGroupScope    -> "rowgroup"

data InputType
  = TextInput
  | NumberInput
  | PasswordInput
  | EmailInput
  | CheckboxInput
  deriving (Eq, Show)

inputType :: InputType -> InputAttribute model action
inputType val = Attribute $ P.type_ $ case val of
  TextInput     -> "text"
  NumberInput   -> "number"
  PasswordInput -> "password"
  EmailInput    -> "email"
  CheckboxInput -> "checkbox"

ariaLabel :: MisoString -> Attribute tag model action
ariaLabel = Attribute . P.aria_ "label"

unsafeAttributes
  :: [Miso.Attribute model action]
  -> [Attribute tag model action]
unsafeAttributes = map Attribute

unwrapAttribute
  :: Attribute tag model action
  -> Miso.Attribute model action
unwrapAttribute (Attribute attr) = attr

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

size :: Int -> InputAttribute model action
size = Attribute . P.size_ . Miso.ms

shown :: Show str => str -> Miso.View context props model action
shown = Miso.text . Miso.ms . show

txt :: ToMisoString str => str -> Miso.View context props model action
txt = Miso.text . Miso.ms

disabled :: CanDisable tag => Bool -> Attribute tag model action 
disabled = Attribute . boolProp "disabled"

value :: String -> InputAttribute model action
value = Attribute . P.value_ . pack
 
onInput
  :: (String -> action)
  -> InputAttribute model action
onInput toAction =
  Attribute (Ev.onInput (toAction . unpack))

onClick :: action -> Attribute tag model action
onClick = Attribute . Ev.onClick
