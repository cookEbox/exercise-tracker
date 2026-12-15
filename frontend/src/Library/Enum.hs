module Library.Enum where

import Data.List (find)

enumValues :: (Enum a, Bounded a) => [a]
enumValues = [minBound .. maxBound]

enumFromShow
  :: (Enum a, Bounded a, Show a)
  => String
  -> Maybe a
enumFromShow str =
  find ((== str) . show) enumValues
