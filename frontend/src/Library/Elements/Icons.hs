module Library.Elements.Icons
  ( paletteSVG
  , undoSVG
  , redoSVG
  , binSVG
  , closeSVG
  , plusSVG
  , minusSVG
  , checkSVG
  , chevronDownSVG
  , chevronUpSVG
  , chevronLeftSVG
  , chevronRightSVG
  , saveSVG
  , editSVG
  , sunSVG
  , moonSVG
  , searchSVG
  , calendarSVG
  ) where

import Miso (View)

import Library.Elements (svg)
import Library.Elements.Attributes
  ( PaintType(..)
  , SvgPathCommands(..)
  , SvgPathComponents(Absolute)
  , cx, cy, r
  , width, height, viewBox
  , fill, stroke, strokeWidth
  , d
  )
import Library.Elements.Tags (SvgTag(..))

icon :: [View context props model action] -> View context props model action
icon = svg SVG
  [ width 20
  , height 20
  , viewBox 0 0 24 24
  , fill NoPaint
  , stroke CurrentColour
  , strokeWidth 1.8
  ]

shape :: [SvgPathCommands] -> View context props model action
shape commands = svg PATH [d (Absolute <$> commands)] []

circle :: Double -> Double -> Double -> View context props model action
circle x y radius = svg CIRCLE [cx x, cy y, r radius] []

dot :: Double -> Double -> Double -> View context props model action
dot x y radius = svg CIRCLE
  [ cx x
  , cy y
  , r radius
  , fill CurrentColour
  , stroke NoPaint
  ] []

paletteSVG :: View context props model action
paletteSVG = icon
  [ shape
    [ M 12 3
    , C 6.7 3 3 6.7 3 11.5
    , C 3 16.8 7.2 21 12.4 21
    , C 14 21 15 20 15 18.5
    , C 15 17.6 14.4 16.8 14.4 16
    , C 14.4 14.9 15.3 14.1 16.5 14.1
    , H 18
    , C 20 14.1 21 12.6 21 10.5
    , C 21 6.3 16.8 3 12 3
    , Z
    ]
  , dot 8 8.7 1.25
  , dot 12 6.5 1.25
  , dot 16.2 8.4 1.25
  , dot 6.8 13.2 1.25
  ]

undoSVG :: View context props model action
undoSVG = icon
  [ shape
    [ M 9 5
    , L 4 10
    , L 9 15
    , M 4 10
    , H 14
    , C 18.5 10 20 13 20 18
    ]
  ]

redoSVG :: View context props model action
redoSVG = icon
  [ shape
    [ M 15 5
    , L 20 10
    , L 15 15
    , M 20 10
    , H 10
    , C 5.5 10 4 13 4 18
    ]
  ]

binSVG :: View context props model action
binSVG = icon
  [ shape
    [ M 4 7, H 20
    , M 9 7, V 4, H 15, V 7
    , M 6 7, L 7 20, H 17, L 18 7
    , M 10 10, V 17
    , M 14 10, V 17
    ]
  ]

closeSVG :: View context props model action
closeSVG = icon
  [ shape [M 6 6, L 18 18, M 18 6, L 6 18] ]

plusSVG :: View context props model action
plusSVG = icon
  [ shape [M 5 12, H 19, M 12 5, V 19] ]

minusSVG :: View context props model action
minusSVG = icon
  [ shape [M 5 12, H 19] ]

checkSVG :: View context props model action
checkSVG = icon
  [ shape [M 5 12, L 10 17, L 19 7] ]

chevronDownSVG :: View context props model action
chevronDownSVG = icon
  [ shape [M 6 9, L 12 15, L 18 9] ]

chevronUpSVG :: View context props model action
chevronUpSVG = icon
  [ shape [M 6 15, L 12 9, L 18 15] ]

chevronLeftSVG :: View context props model action
chevronLeftSVG = icon
  [ shape [M 15 6, L 9 12, L 15 18] ]

chevronRightSVG :: View context props model action
chevronRightSVG = icon
  [ shape [M 9 6, L 15 12, L 9 18] ]

saveSVG :: View context props model action
saveSVG = icon
  [ shape
    [ M 3 3, H 16, L 21 8, V 21, H 3, Z
    , M 7 3, V 9, H 16, V 3
    , M 7 21, V 14, H 17, V 21
    ]
  ]

editSVG :: View context props model action
editSVG = icon
  [ shape
    [ M 3 21, L 4 16, L 17 3, L 21 7, L 8 20, Z
    , M 14.5 5.5, L 18.5 9.5
    , M 4 16, L 8 20
    ]
  ]

sunSVG :: View context props model action
sunSVG = icon
  [ circle 12 12 4
  , shape
    [ M 12 2, V 5
    , M 12 19, V 22
    , M 2 12, H 5
    , M 19 12, H 22
    , M 5 5, L 7 7
    , M 17 17, L 19 19
    , M 19 5, L 17 7
    , M 7 17, L 5 19
    ]
  ]

moonSVG :: View context props model action
moonSVG = icon
  [ shape
    [ M 20.5 14.5
    , C 17.1 15.7 13.3 14.6 11.2 11.8
    , C 9.2 9.2 9 5.8 10.6 3.3
    , C 5.3 4.1 2.1 9.4 3.6 14.4
    , C 5.1 20.2 11.6 22.4 16.4 19.4
    , C 18.4 18.2 19.7 16.6 20.5 14.5
    , Z
    ]
  ]

searchSVG :: View context props model action
searchSVG = icon
  [ circle 10 10 6
  , shape [M 14.3 14.3, L 21 21]
  ]

calendarSVG :: View context props model action
calendarSVG = icon
  [ shape
    [ M 4 5, H 20, V 21, H 4, Z
    , M 8 2.5, V 7.5
    , M 16 2.5, V 7.5
    , M 4 10, H 20
    ]
  ]
