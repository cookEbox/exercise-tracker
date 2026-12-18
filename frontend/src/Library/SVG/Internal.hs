{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RoleAnnotations #-}

module Library.SVG.Internal
  ( SvgAttribute(..)
  , unwrapSvgAttribute
  ) where

import Miso qualified as Miso

import Library.SVG.Tags (SvgTagName)

type role SvgAttribute nominal nominal nominal

newtype SvgAttribute (tag :: SvgTagName) model action =
  SvgAttribute (Miso.Attribute model action)

unwrapSvgAttribute :: SvgAttribute tag model action -> Miso.Attribute model action
unwrapSvgAttribute (SvgAttribute attr) = attr
