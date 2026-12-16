module Parsing (
    Point(..),
    point,
    number,
    int,
    module Text.ParserCombinators.ReadP
) where

import Data.Char (isDigit)
import Text.ParserCombinators.ReadP

number :: ReadP Int
number = read <$> munch1 isDigit

int :: ReadP Int
int = option id ((negate <$ char '-') +++ (id <$ char '+')) <*> number

data Point = Point Int Int deriving Show
point :: ReadP Point
point = Point <$> int <* char ',' <*> int
