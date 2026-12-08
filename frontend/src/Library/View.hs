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
