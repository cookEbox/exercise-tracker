module Library.CSS
  ( module Miso.CSS
  , Display(..)
  , Alignment(..)
  , Cursor(..)
  , tagRule 
  , classRule
  , display
  , alignItems
  , gap
  , padding
  , paddingXY
  , cursor
  , margin 
  , marginAll 
  , fontSize
  , maxWidth 
  , marginAuto
  , styleSheet
  ) where

import Miso.CSS hiding
  ( display
  , alignItems
  , gap
  , padding
  , cursor
  , margin
  , fontSize
  , maxWidth
  )
import Miso.CSS qualified as Base
import Library.Elements (HtmlTag(..), CssClass(..))

styleSheet :: [Styles] -> StyleSheet
styleSheet = sheet_

-- Display

data Display
  = Block
  | Inline
  | InlineBlock
  | Flex
  | Grid
  | None
  deriving (Eq, Show)

display :: Display -> Style
display value = Base.display $ case value of
  Block       -> "block"
  Inline      -> "inline"
  InlineBlock -> "inline-block"
  Flex        -> "flex"
  Grid        -> "grid"
  None        -> "none"

-- Alignment

data Alignment
  = Start
  | Centre
  | Center
  | End
  | Stretch
  deriving (Eq, Show)

alignItems :: Alignment -> Style
alignItems value = Base.alignItems $ case value of
  Start   -> "flex-start"
  Center  -> "center"
  Centre  -> "center"
  End     -> "flex-end"
  Stretch -> "stretch"

-- Spacing

gap :: Double -> Style
gap = Base.gap . Base.rem

padding :: Double -> Style
padding = Base.padding . Base.rem

paddingXY :: Double -> Double -> Style
paddingXY vertical horizontal =
  Base.padding
    (Base.rem vertical <> " " <> Base.rem horizontal)

margin :: Double -> Double -> Style
margin vertical horizontal =
  Base.margin
    (Base.rem vertical <> " " <> Base.rem horizontal)

marginAll :: Double -> Style
marginAll = Base.margin . Base.rem

fontSize :: Double -> Style
fontSize = Base.fontSize . Base.rem

maxWidth :: Double -> Style
maxWidth = Base.maxWidth . Base.rem

marginAuto :: Double -> Style
marginAuto vertical =
  Base.margin (Base.rem vertical <> " auto")

-- Cursor

data Cursor = Pointer | CursorDefault
  deriving (Eq, Show)

cursor :: Cursor -> Style
cursor Pointer       = Base.cursor "pointer"
cursor CursorDefault = Base.cursor "default"

tagRule :: HtmlTag a => a -> [Style] -> Styles
tagRule = selector_ . tagName

classRule :: CssClass a => a -> [Style] -> Styles
classRule = selector_ 
          . ("." <>)
          . className
