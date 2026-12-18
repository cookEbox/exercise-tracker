{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures    #-}
{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE DeriveFoldable     #-}
{-# LANGUAGE GADTs #-}

module Library.Elements.Attributes
  ( -- * Attribute types
    Attribute
  , InputAttribute
    -- * Table headers
  , Scope(..)
  , scope
    -- * Inputs
  , InputType(..)
  , inputType
  , size
    -- * Form controls
  , CanDisable
  , disabled
    -- * Value controls 
  , HasValue
  , value
    -- * Accessibility
  , ariaLabel
    -- * Events
  , onInput
  , onClick
  , CanChange 
  , onChange
  -- * Selection 
  , selected
  -- * Svg 
  , PaintType(..)
  , cx, cy, r, rx, ry 
  , width, height 
  , viewBox
  , fill, stroke 
  , strokeWidth
  , SvgPathCommands(..) 
  , SvgPathComponents(..) 
  , SvgPathComponent
  , SvgPath 
  , Flag(..)
  , d
  ) where

import Miso (MisoString, toMisoString)
import Miso.Property (boolProp)
import Miso.String qualified as MS 
import Miso qualified as Miso
import Miso.Html.Event qualified as Ev
import Miso.Html.Property qualified as P
import Miso.Svg.Property qualified as SP

import Library.Elements.Internal (Attribute(..), InputAttribute, SvgAttribute (SvgAttribute))
import Library.Elements.Tags (TagName(..), SvgTagName(..))
import Data.Foldable (Foldable(toList))

data Scope
  = ColumnScope
  | RowScope
  | ColumnGroupScope
  | RowGroupScope
  deriving (Eq, Show)

scope :: Scope -> Attribute 'HeaderCellTag model action
scope val = Attribute $ P.scope_ $ case val of
  ColumnScope      -> "col"
  RowScope         -> "row"
  ColumnGroupScope -> "colgroup"
  RowGroupScope    -> "rowgroup"

data InputType
  = TextInput
  | NumberInput
  | PasswordInput
  | EmailInput
  | CheckboxInput
  deriving (Eq, Show)

inputType :: InputType -> InputAttribute model action
inputType val = Attribute $ P.type_ $ case val of
  TextInput     -> "text"
  NumberInput   -> "number"
  PasswordInput -> "password"
  EmailInput    -> "email"
  CheckboxInput -> "checkbox"

size :: Int -> InputAttribute model action
size = Attribute . P.size_ . Miso.ms

value :: HasValue tag => String -> Attribute tag model action
value = Attribute . P.value_ . MS.pack

class CanDisable (tag :: TagName)

instance CanDisable 'InputTag
instance CanDisable 'ButtonTag
instance CanDisable 'TextareaTag

disabled :: CanDisable tag => Bool -> Attribute tag model action
disabled = Attribute . boolProp "disabled"

ariaLabel :: MisoString -> Attribute tag model action
ariaLabel = Attribute . P.aria_ "label"

onInput :: (String -> action) -> InputAttribute model action
onInput toAction =
  Attribute (Ev.onInput (toAction . MS.unpack))

onClick :: action -> Attribute tag model action
onClick = Attribute . Ev.onClick

class HasValue (tag :: TagName)

instance HasValue 'InputTag
instance HasValue 'SelectTag
instance HasValue 'OptionTag

class CanChange (tag :: TagName)

instance CanChange 'InputTag
instance CanChange 'SelectTag
instance CanChange 'TextareaTag

onChange
  :: CanChange tag
  => (String -> action)
  -> Attribute tag model action
onChange toAction =
  Attribute (Ev.onChange (toAction . MS.unpack)) 

selected :: Bool -> Attribute 'OptionTag model action
selected = Attribute . boolProp "selected"

data Four a = Four a a a a deriving (Functor, Foldable)

unFour :: Show a => Four a -> String
unFour = unwords . toList . fmap show

data PaintType 
  = NoPaint
  | CurrentColour
  deriving (Show, Eq)

renderPaint :: PaintType -> MisoString 
renderPaint NoPaint = MS.pack "none"
renderPaint CurrentColour = MS.pack "currentColor"

class HasCentre (tag :: SvgTagName)

instance HasCentre 'SvgCircleTag
instance HasCentre 'SvgEllipseTag

cx :: HasCentre tag => Double -> SvgAttribute tag model action 
cx = SvgAttribute . SP.cx_ . toMisoString
cy :: HasCentre tag => Double -> SvgAttribute tag model action 
cy = SvgAttribute . SP.cy_ . toMisoString

r :: Double -> SvgAttribute SvgCircleTag model action 
r = SvgAttribute . SP.r_ . toMisoString

rx :: Double -> SvgAttribute SvgEllipseTag model action 
rx = SvgAttribute . SP.rx_ . toMisoString

ry :: Double -> SvgAttribute SvgEllipseTag model action 
ry = SvgAttribute . SP.ry_ . toMisoString

width :: Double -> SvgAttribute SvgTag model action
width = SvgAttribute . P.width_ . toMisoString

height :: Double -> SvgAttribute SvgTag model action
height = SvgAttribute . P.height_ . toMisoString

viewBox :: Double -> Double -> Double -> Double -> SvgAttribute SvgTag model action
viewBox n1 n2 n3 n4 = SvgAttribute . SP.viewBox_ . toMisoString . unFour $ Four n1 n2 n3 n4

fill :: PaintType -> SvgAttribute tag model action
fill = SvgAttribute . SP.fill_ . renderPaint

stroke :: PaintType -> SvgAttribute tag model action 
stroke = SvgAttribute . SP.stroke_ . renderPaint

strokeWidth :: Double -> SvgAttribute tag model action 
strokeWidth = SvgAttribute . SP.strokeWidth_ . toMisoString

data Flag
  = Off
  | On
  deriving (Eq, Show)

data SvgPathCommands
  = M Double Double
  | L Double Double 
  | H Double
  | V Double
  | S Double Double Double Double
  | C Double Double Double Double Double Double
  | Q Double Double Double Double
  | T Double Double 
  | A Double Double Double Flag Flag Double Double
  | Z
  deriving (Eq, Show)

data SvgPathComponents a
  = Absolute a
  | Relative a
  deriving (Show, Eq, Functor)

type SvgPathComponent = SvgPathComponents SvgPathCommands

type SvgPath = [SvgPathComponent]

renderFlag :: Flag -> MisoString
renderFlag Off = "0"
renderFlag On  = "1"

renderNumber :: Double -> MisoString
renderNumber = MS.pack . show

renderSvgCommand :: SvgPathCommands -> MisoString
renderSvgCommand command = case command of
  M x y               -> render "M" [x, y]
  L x y               -> render "L" [x, y]
  H x                 -> render "H" [x]
  V y                 -> render "V" [y]
  S x2 y2 x y         -> render "S" [x2, y2, x, y]
  C x1 y1 x2 y2 x y   -> render "C" [x1, y1, x2, y2, x, y]
  Q x1 y1 x y         -> render "Q" [x1, y1, x, y]
  T x y               -> render "T" [x, y]
  A rx' ry' rot large sweep x y ->
    MS.unwords
      [ "A"
      , renderNumber rx'
      , renderNumber ry'
      , renderNumber rot
      , renderFlag large
      , renderFlag sweep
      , renderNumber x
      , renderNumber y
      ]
  Z -> "Z"
  where
    render :: MisoString -> [Double] -> MisoString
    render letter numbers =
      MS.unwords (letter : map renderNumber numbers)

renderSvgComponent :: SvgPathComponent -> MisoString
renderSvgComponent (Absolute a) = renderSvgCommand a
renderSvgComponent (Relative a) = MS.toLower $ renderSvgCommand a

renderSvgPath :: SvgPath -> MisoString 
renderSvgPath = MS.unwords . fmap renderSvgComponent

d :: SvgPath -> SvgAttribute 'SvgPathTag model action
d = SvgAttribute . SP.d_ . renderSvgPath
