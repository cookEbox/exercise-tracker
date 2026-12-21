{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeFamilies        #-}
{-# LANGUAGE TypeOperators       #-}

module Library.CSS
  ( module Miso.CSS
  , module Library.CSS.Selectors
    -- * Display and layout
  , Display(..), display
    -- * Alignment
  , Alignment(..), alignItems
  , TextAlignment(..), textAlign
  , VerticalAlignment(..), verticalAlign
  , Justification(..), justifyContent
  , autoFitColumns, horizontalScroll
  , autoFillColumns, wrappingMaxWidth
    -- * Spacing and dimensions
  , gap, padding, paddingXY, margin, fontWeight
  , marginAll, marginAuto, maxWidth, fontSize
  , Width(..), width
    -- * Borders and outlines
  , BorderCollapse(..), borderCollapse
  , LineStyle(..), borderStyle, outline
    -- * Cursor
  , Cursor(..), cursor
    -- * Colour
  , hex
    -- * Stylesheet construction
  , styleSheet
  ) where

import Data.Proxy (Proxy(..))
import GHC.TypeNats (KnownNat, natVal, type (<=))
import Numeric (showHex)
import Miso qualified

import Miso.CSS hiding
  ( selector_, display, alignItems, gap, padding, margin, fontSize, maxWidth
  , textAlign, borderCollapse, borderStyle, outline, cursor, fontWeight, verticalAlign
  , justifyContent, width, hex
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

fontWeight :: Double -> Style
fontWeight = Base.fontWeight . Miso.ms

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

data VerticalAlignment
  = VerticalTop
  | VerticalMiddle
  | VerticalBottom
  | VerticalBaseline
  deriving (Eq, Show)

verticalAlign :: VerticalAlignment -> Style
verticalAlign alignment = Base.verticalAlign $
  case alignment of
    VerticalTop      -> "top"
    VerticalMiddle   -> "middle"
    VerticalBottom   -> "bottom"
    VerticalBaseline -> "baseline"

data Justification
  = JustifyStart
  | JustifyCentre
  | JustifyEnd
  | SpaceBetween
  | SpaceAround
  | SpaceEvenly
  deriving (Eq, Show)

justifyContent :: Justification -> Style
justifyContent justification = Base.justifyContent $
  case justification of
    JustifyStart  -> "flex-start"
    JustifyCentre -> "center"
    JustifyEnd    -> "flex-end"
    SpaceBetween  -> "space-between"
    SpaceAround   -> "space-around"
    SpaceEvenly   -> "space-evenly"

data Width
  = WidthRem Double
  | WidthPx Int
  | WidthPercent Double
  | AutoWidth
  | FitContent
  deriving (Eq, Show)

width :: Width -> Style
width value = Base.width $
  case value of
    WidthRem n     -> Base.rem n
    WidthPx n      -> Base.px n
    WidthPercent n -> Base.pct n
    AutoWidth      -> "auto"
    FitContent     -> "fit-content"

hex :: forall n. (KnownNat n, n <= 0xffffff) => Color
hex = Base.hex (Miso.ms padded)
  where
    digits = showHex (natVal (Proxy @n)) ""
    padded = replicate (6 - length digits) '0' <> digits

autoFitColumns :: Double -> Style
autoFitColumns minimumWidth =
  Base.gridTemplateColumns $
    "repeat(auto-fit, minmax(min(100%, "
    <> Base.rem minimumWidth
    <> "), 1fr))"

autoFillColumns :: Double -> Style
autoFillColumns minimumWidth =
  Base.gridTemplateColumns $
    "repeat(auto-fill, minmax(min(100%, "
    <> Base.rem minimumWidth
    <> "), 1fr))"

horizontalScroll :: Style
horizontalScroll = Base.overflowX "auto"

wrappingMaxWidth :: Double -> Double -> Double -> Style
wrappingMaxWidth cardWidth cardGap containerPadding =
  Base.maxWidth $
    "max(" <> minimumWidth <> ", " <> roundedWidth <> ")"
  where
    minimumWidth =
      "min(" <> Base.rem cardWidth
      <> ", 100% - " <> Base.rem totalPadding <> ")"

    roundedWidth =
      "round(down, 100% - " <> Base.rem (totalPadding - cardGap)
      <> ", " <> Base.rem (cardWidth + cardGap) <> ")"
      <> " - " <> Base.rem cardGap

    totalPadding = containerPadding * 2
