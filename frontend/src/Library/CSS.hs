module Library.CSS
  ( module Miso.CSS
  , module Library.CSS.Selectors
    -- * Display and layout
  , Display(..), display
    -- * Alignment
  , Alignment(..), alignItems
  , TextAlignment(..), textAlign
    -- * Spacing and dimensions
  , gap, padding, paddingXY, margin
  , marginAll, marginAuto, maxWidth, fontSize
    -- * Borders and outlines
  , BorderCollapse(..), borderCollapse
  , LineStyle(..), borderStyle, outline
    -- * Cursor
  , Cursor(..), cursor
    -- * Stylesheet construction
  , styleSheet
  ) where

import Miso.CSS hiding
  ( selector_, display, alignItems, gap, padding, margin, fontSize, maxWidth
  , textAlign, borderCollapse, borderStyle, outline, cursor
  )
import Miso.CSS qualified as Base
import Miso.String (MisoString)

import Library.CSS.Selectors

styleSheet :: [Styles] -> StyleSheet
styleSheet = sheet_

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

gap :: Double -> Style
gap = Base.gap . Base.rem

padding :: Double -> Style
padding = Base.padding . Base.rem

paddingXY :: Double -> Double -> Style
paddingXY vertical horizontal = Base.padding (Base.rem vertical <> " " <> Base.rem horizontal)

margin :: Double -> Double -> Style
margin vertical horizontal = Base.margin (Base.rem vertical <> " " <> Base.rem horizontal)

marginAll :: Double -> Style
marginAll = Base.margin . Base.rem

marginAuto :: Double -> Style
marginAuto vertical = Base.margin (Base.rem vertical <> " auto")

maxWidth :: Double -> Style
maxWidth = Base.maxWidth . Base.rem

fontSize :: Double -> Style
fontSize = Base.fontSize . Base.rem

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
lineStyleName Solid = "solid"
lineStyleName Dashed = "dashed"
lineStyleName Dotted = "dotted"
lineStyleName DoubleLine = "double"
lineStyleName NoLine = "none"

borderStyle :: LineStyle -> Style
borderStyle = Base.borderStyle . lineStyleName

outline :: Int -> LineStyle -> Style
outline pixels lineStyle = Base.outline (Base.px pixels <> " " <> lineStyleName lineStyle)

data Cursor
  = Pointer
  | CursorDefault
  deriving (Eq, Show)

cursor :: Cursor -> Style
cursor Pointer = Base.cursor "pointer"
cursor CursorDefault = Base.cursor "default"
