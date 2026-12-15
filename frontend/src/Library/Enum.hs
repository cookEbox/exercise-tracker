module Library.Enum where

import Data.List (find)

enumFromShow
  :: (Enum a, Bounded a, Show a)
  => String
  -> Maybe a
enumFromShow str =
  find ((== str) . show) [minBound .. maxBound]
