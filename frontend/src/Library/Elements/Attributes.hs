{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures    #-}

module Library.Elements.Attributes
  ( -- * Attribute types
    Attribute
  , InputAttribute
    -- * Table headers
  , Scope(..)
  , scope
    -- * Inputs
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
  ) where

import Miso (MisoString)
import Miso.Property (boolProp)
import Miso.String qualified as MS 
import Miso qualified as Miso
import Miso.Html.Event qualified as Ev
import Miso.Html.Property qualified as P

import Library.Elements.Internal (Attribute(..), InputAttribute)
import Library.Elements.Tags (TagName(..))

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

size :: Int -> InputAttribute model action
size = Attribute . P.size_ . Miso.ms

value :: HasValue tag => String -> Attribute tag model action
value = Attribute . P.value_ . MS.pack

class CanDisable (tag :: TagName)

instance CanDisable 'InputTag
instance CanDisable 'ButtonTag
instance CanDisable 'TextareaTag

disabled :: CanDisable tag => Bool -> Attribute tag model action
disabled = Attribute . boolProp "disabled"

ariaLabel :: MisoString -> Attribute tag model action
ariaLabel = Attribute . P.aria_ "label"

onInput :: (String -> action) -> InputAttribute model action
onInput toAction =
  Attribute (Ev.onInput (toAction . MS.unpack))

onClick :: action -> Attribute tag model action
onClick = Attribute . Ev.onClick

class HasValue (tag :: TagName)

instance HasValue 'InputTag
instance HasValue 'SelectTag
instance HasValue 'OptionTag

class CanChange (tag :: TagName)

instance CanChange 'InputTag
instance CanChange 'SelectTag
instance CanChange 'TextareaTag

onChange
  :: CanChange tag
  => (String -> action)
  -> Attribute tag model action
onChange toAction =
  Attribute (Ev.onChange (toAction . MS.unpack)) 

selected :: Bool -> Attribute 'OptionTag model action
selected = Attribute . boolProp "selected"
