module Library.View where

import Miso (View)
import Miso.CSS qualified as CSS
import Miso.Html qualified as Html
import Library.Elements
import Library.Enum (enumValues)

withStyleSheet
  :: CSS.StyleSheet
  -> Miso.View context props model action
  -> Miso.View context props model action
withStyleSheet stylesheet content =
  el DIV
    [ Html.style_ [] (CSS.renderStyleSheet stylesheet)
    , content
    ]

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
  dropDownFrom [(choice, label choice) | choice <- enumValues]
