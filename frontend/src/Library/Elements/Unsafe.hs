module Library.Elements.Unsafe
  (unsafeAttributes)
  where

import Miso qualified as Miso

import Library.Elements.Internal (Attribute(..))

-- | Bypass tag-to-attribute compatibility checks for exceptional use and
-- prototyping. This does not imply memory unsafety; migrate to typed
-- attributes when the corresponding abstraction becomes available.
{-# WARNING in "x-unsafe-html" unsafeAttributes
    "Bypasses HTML attribute compatibility checks." #-}
unsafeAttributes :: [Miso.Attribute model action] -> [Attribute tag model action]
unsafeAttributes = map Attribute
