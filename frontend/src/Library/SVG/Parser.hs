module Library.SVG.Parser
  ( parseSvgPath
  ) where

import Control.Monad (void)
import Data.Char (toLower)
import Data.Scientific (Scientific, scientific, toRealFloat)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char (char, digitChar)
import Text.Megaparsec.Char.Lexer qualified as L

import Miso.String (MisoString, unpack)

import Library.SVG.Path
  ( SvgPathCommand(..)
  , SvgPathComponents(..)
  , SvgPathComponent
  , SvgPath, ArcFlag(..)
  )

type Parser = Parsec Void String

spaceConsumer :: Parser ()
spaceConsumer = void $
  takeWhileP (Just "SVG whitespace") (`elem` [' ', '\t', '\n', '\r', '\f'])

lexeme :: Parser a -> Parser a
lexeme = L.lexeme spaceConsumer

argumentSeparator :: Parser ()
argumentSeparator = void $ optional (lexeme (char ','))

leadingDecimal :: Parser Scientific
leadingDecimal = do
  _      <- char '.'
  digits <- some digitChar
  power  <- option 0 $
    oneOf ("eE" :: String) *> L.signed (pure ()) L.decimal
  let decimalPlaces = length digits
      -- TODO: Replace read with a total conversion.
      -- Safe here because some digitChar guarantees nonempty decimal digits.
      coefficient = read digits :: Integer
  pure $ scientific coefficient (power - decimalPlaces)

number :: Parser Scientific
number = lexeme (L.scientific <|> leadingDecimal)

signedNumber :: Parser Scientific
signedNumber = L.signed (pure ()) number

parseNumber :: Parser Double
parseNumber = do
  value <- toRealFloat <$> signedNumber
  if isNaN value || isInfinite value
    then fail "SVG number is outside the finite Double range"
    else pure value

nextNumber :: Parser Double
nextNumber = argumentSeparator *> parseNumber

parseFlag :: Parser ArcFlag
parseFlag = lexeme $
      (Off <$ char '0')
  <|> (On  <$ char '1')

nextFlag :: Parser ArcFlag
nextFlag = argumentSeparator *> parseFlag

parseCommandLetter
  :: Char
  -> Parser (SvgPathCommand -> SvgPathComponent)
parseCommandLetter letter = lexeme $
      (Absolute <$ char letter)
  <|> (Relative <$ char (toLower letter))

parseCommandGroups
  :: Char
  -> Parser SvgPathCommand
  -> Parser SvgPathCommand
  -> Parser SvgPath
parseCommandGroups letter first following = do
  wrap     <- parseCommandLetter letter
  initial  <- first
  repeated <- many (argumentSeparator *> following)
  pure $ map wrap (initial : repeated)

repeatCommand :: Char -> Parser SvgPathCommand -> Parser SvgPath
repeatCommand letter args = parseCommandGroups letter args args

parseMove :: Parser SvgPath
parseMove = parseCommandGroups 'M'
  (M <$> parseNumber <*> nextNumber)
  (L <$> parseNumber <*> nextNumber)

parseClose :: Parser SvgPath
parseClose = do
  wrap <- parseCommandLetter 'Z'
  pure [wrap Z]

parseCommand :: Parser SvgPath
parseCommand = choice
  [ parseMove
  , repeatCommand 'L' ( L <$> parseNumber <*> nextNumber )
  , repeatCommand 'H' ( H <$> parseNumber )
  , repeatCommand 'V' ( V <$> parseNumber )
  , repeatCommand 'S' ( S <$> parseNumber <*> nextNumber <*> nextNumber <*> nextNumber )
  , repeatCommand 'C' ( C <$> parseNumber <*> nextNumber <*> nextNumber
                          <*> nextNumber  <*> nextNumber <*> nextNumber
                      )
  , repeatCommand 'Q' ( Q <$> parseNumber <*> nextNumber <*> nextNumber <*> nextNumber )
  , repeatCommand 'T' ( T <$> parseNumber <*> nextNumber )
  , repeatCommand 'A' ( A <$> parseNumber <*> nextNumber <*> nextNumber
                          <*> nextFlag    <*> nextFlag
                          <*> nextNumber  <*> nextNumber
                      )
  , parseClose
  ] <?> "SVG path command"

svgPathParser :: Parser SvgPath
svgPathParser = do
  spaceConsumer
  path <- ([] <$ eof) <|> nonEmptyPath
  eof
  pure path
  where
    nonEmptyPath = do
      first <- parseMove
      rest  <- concat <$> many parseCommand
      pure (first <> rest)

parseSvgPath :: MisoString -> Either (ParseErrorBundle String Void) SvgPath
parseSvgPath = runParser svgPathParser "SVG path" . unpack
