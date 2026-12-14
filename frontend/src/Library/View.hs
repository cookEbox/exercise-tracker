module Library.View where

import Miso (View)
import General.Elements 
import Miso.String (ToMisoString)

validationErrorsShow
  :: ToMisoString message
  => Maybe message
  -> [Miso.View context props model action]
validationErrorsShow Nothing = []
validationErrorsShow (Just message) =
  [elClass P ValidationErrorClass [txt message]]

dropDownFrom
  :: Eq a
  => [(a, String)]
  -> a
  -> (a -> action)
  -> Miso.View context props model action
dropDownFrom options current toAction =
  elAttr SELECT [onChange change]
    (map option indexed)
  where
    indexed = zip (map show [0 :: Int ..]) options

    option (key, (choice, label)) =
      elAttr OPTION
        [ value key
        , selected (choice == current)
        ]
        [txt label]

    change key =
      case lookup key indexed of
        Just (choice, _) -> toAction choice
        Nothing          -> toAction current

autoDropDown
  :: (Eq a, Enum a, Bounded a)
  => (a -> String)
  -> a
  -> (a -> action)
  -> Miso.View context props model action
autoDropDown label =
  dropDownFrom [(choice, label choice) | choice <- [minBound .. maxBound]]
