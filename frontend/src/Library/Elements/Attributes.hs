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
  , value

    -- * Form controls
  , CanDisable
  , disabled

    -- * Accessibility
  , ariaLabel

    -- * Events
  , onInput
  , onClick
  ) where

import Miso (MisoString)
import Miso.Property (boolProp)
import Miso.String (pack, unpack)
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

value :: String -> InputAttribute model action
value = Attribute . P.value_ . pack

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
  Attribute (Ev.onInput (toAction . unpack))

onClick :: action -> Attribute tag model action
onClick = Attribute . Ev.onClick
