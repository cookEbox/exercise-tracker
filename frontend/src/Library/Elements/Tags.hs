{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE GADTs         #-}
{-# LANGUAGE KindSignatures #-}

module Library.Elements.Tags
  ( TagName(..)
  , Tag(..)
  , HtmlTag(..)
  , CssClass(..)
  , SvgTagName(..)
  , SvgTag(..)
  , svgTagName
  ) where

import Miso (MisoString)

data SvgTagName 
  = SvgTag
  | SvgCircleTag
  | SvgEllipseTag
  | SvgPathTag

data SvgTag (tag :: SvgTagName) where 
  SVG     :: SvgTag 'SvgTag
  CIRCLE  :: SvgTag 'SvgCircleTag
  ELLIPSE :: SvgTag 'SvgEllipseTag
  PATH    :: SvgTag 'SvgPathTag

class HtmlTag a where
  tagName :: a -> MisoString

class CssClass a where
  className :: a -> MisoString

data TagName
  = BodyTag
  | MainTag
  | DivTag
  | Heading1Tag
  | Heading2Tag
  | ParagraphTag
  | ButtonTag
  | StrongTag
  | TextareaTag
  | InputTag
  | LabelTag
  | TableTag
  | TableHeadTag
  | TableBodyTag
  | RowTag
  | HeaderCellTag
  | TableCellTag
  | SelectTag
  | OptionTag

data Tag (tag :: TagName) where
  BODY        :: Tag 'BodyTag
  MAIN        :: Tag 'MainTag
  DIV         :: Tag 'DivTag
  H1          :: Tag 'Heading1Tag
  H2          :: Tag 'Heading2Tag
  P           :: Tag 'ParagraphTag
  BUTTON      :: Tag 'ButtonTag
  STRONG      :: Tag 'StrongTag
  TEXTAREA    :: Tag 'TextareaTag
  INPUT       :: Tag 'InputTag
  LABEL       :: Tag 'LabelTag
  TABLE       :: Tag 'TableTag
  THEAD       :: Tag 'TableHeadTag
  TBODY       :: Tag 'TableBodyTag
  TR          :: Tag 'RowTag
  TH          :: Tag 'HeaderCellTag
  TD          :: Tag 'TableCellTag
  SELECT      :: Tag 'SelectTag
  OPTION      :: Tag 'OptionTag

instance HtmlTag (Tag tag) where
  tagName BODY     = "body"
  tagName MAIN     = "main"
  tagName DIV      = "div"
  tagName H1       = "h1"
  tagName H2       = "h2"
  tagName P        = "p"
  tagName BUTTON   = "button"
  tagName STRONG   = "strong"
  tagName TEXTAREA = "textarea"
  tagName INPUT    = "input"
  tagName LABEL    = "label"
  tagName TABLE    = "table"
  tagName THEAD    = "thead"
  tagName TBODY    = "tbody"
  tagName TR       = "tr"
  tagName TH       = "th"
  tagName TD       = "td"
  tagName SELECT   = "select"
  tagName OPTION   = "option"

svgTagName :: SvgTag tag -> MisoString
svgTagName SVG     = "svg"
svgTagName CIRCLE  = "circle"
svgTagName ELLIPSE = "ellipse"
svgTagName PATH    = "path"
