{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RoleAnnotations #-}

module Library.Elements.Internal
  ( Attribute(..), InputAttribute, unwrapAttribute ) where

import Miso qualified as Miso

import Library.Elements.Tags (TagName(InputTag))

type role Attribute nominal nominal nominal

newtype Attribute (tag :: TagName) model action =
  Attribute (Miso.Attribute model action)

type InputAttribute model action = Attribute 'InputTag model action

unwrapAttribute :: Attribute tag model action -> Miso.Attribute model action
unwrapAttribute (Attribute attr) = attr
