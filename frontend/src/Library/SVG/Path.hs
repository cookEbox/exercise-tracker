{-# LANGUAGE DeriveFunctor #-}

module Library.SVG.Path
  ( ArcFlag(..)
  , SvgPathCommand(..)
  , SvgPathComponents(..)
  , SvgPathComponent
  , SvgPath
  , renderSvgPath
  ) where

import Miso (MisoString)
import Miso.String qualified as MS

data ArcFlag
  = Off
  | On
  deriving (Eq, Show)

data SvgPathCommand
  = M Double Double
  | L Double Double
  | H Double
  | V Double
  | S Double Double Double Double
  | C Double Double Double Double Double Double
  | Q Double Double Double Double
  | T Double Double
  | A Double Double Double ArcFlag ArcFlag Double Double
  | Z
  deriving (Eq, Show)

data SvgPathComponents a
  = Absolute a
  | Relative a
  deriving (Show, Eq, Functor)

type SvgPathComponent = SvgPathComponents SvgPathCommand

type SvgPath = [SvgPathComponent]

renderFlag :: ArcFlag -> MisoString
renderFlag Off = "0"
renderFlag On  = "1"

renderNumber :: Double -> MisoString
renderNumber = MS.pack . show

renderSvgCommand :: SvgPathCommand -> MisoString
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
