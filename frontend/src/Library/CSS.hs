{-# LANGUAGE TypeApplications #-}

module Library.CSS
  ( module Miso.CSS
  , Display(..)
  , Alignment(..)
  , Cursor(..)
  , PseudoClass(..)
  , TextAlignment(..)
  , BorderCollapse(..)
  , LineStyle(..)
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
  , pseudoName 
  , withPseudo
  , (<:)
  , classTagSelector
  , selectorRule
  , textAlign
  , borderCollapse
  , lineStyleName
  , borderStyle
  , outline
  , tagSelector
  , classSelector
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
  , textAlign
  , borderCollapse
  , borderStyle
  , outline
  )
import Miso.CSS qualified as Base
import Library.Elements (HtmlTag(..), CssClass(..))
import Miso.Html.Property (size_)
import Miso.String (MisoString, pack)
import Miso (Attribute)

newtype Selector = Selector MisoString deriving (Eq, Show)

data PseudoClass
  = Focus
  | FocusVisible
  | Hover
  | Disabled
  | Enabled
  deriving (Eq, Show)

pseudoName :: PseudoClass -> MisoString
pseudoName Focus        = "focus"
pseudoName FocusVisible = "focus-visible"
pseudoName Hover        = "hover"
pseudoName Disabled     = "disabled"
pseudoName Enabled      = "enabled"

infixl 7 <:

(<:) :: Selector -> PseudoClass -> Selector
(Selector name) <: pseudo =
  Selector (name <> ":" <> pseudoName pseudo)

withPseudo :: Selector -> PseudoClass -> Selector
withPseudo (Selector name) pseudo =
  Selector (name <> ":" <> pseudoName pseudo)

tagSelector :: HtmlTag tag => tag -> Selector
tagSelector = Selector . tagName

classSelector :: CssClass cls => cls -> Selector
classSelector = Selector . ("." <>) . className

classTagSelector
  :: (CssClass cls, HtmlTag tag)
  => cls
  -> tag
  -> Selector
classTagSelector cls tag = Selector 
  ("." <> className cls <> " " <> tagName tag)

selectorRule :: Selector -> [Style] -> Styles
selectorRule (Selector name) = Base.selector_ name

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

data BorderCollapse
  = Collapse
  | Separate
  deriving (Eq, Show)

borderCollapse :: BorderCollapse -> Style
borderCollapse Collapse = Base.borderCollapse "collapse"
borderCollapse Separate = Base.borderCollapse "separate"

data LineStyle
  = Solid
  | Dashed
  | Dotted
  | DoubleLine
  | NoLine
  deriving (Eq, Show) 

lineStyleName :: LineStyle -> MisoString
lineStyleName Solid      = "solid"
lineStyleName Dashed     = "dashed"
lineStyleName Dotted     = "dotted"
lineStyleName DoubleLine = "double"
lineStyleName NoLine     = "none"

borderStyle :: LineStyle -> Style
borderStyle = Base.borderStyle . lineStyleName

outline :: Int -> LineStyle -> Style
outline pixels lineStyle =
  Base.outline
    (Base.px pixels <> " " <> lineStyleName lineStyle)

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

data TextAlignment
  = TextLeft
  | TextRight
  | TextCentre
  | TextJustify
  | TextStart
  | TextEnd
  deriving (Eq, Show)

textAlign :: TextAlignment -> Style
textAlign alignment = Base.textAlign $ case alignment of
  TextLeft    -> "left"
  TextRight   -> "right"
  TextCentre  -> "center"
  TextJustify -> "justify"
  TextStart   -> "start"
  TextEnd     -> "end"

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
tagRule = selectorRule . tagSelector

classRule :: CssClass a => a -> [Style] -> Styles
classRule = selectorRule . classSelector

