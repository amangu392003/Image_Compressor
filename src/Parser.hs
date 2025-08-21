{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-BAR-4-1-compressor-oleg.semikopenko
-- File description:
-- Parser
-}

module Parser
    ( parseInput
    , Point
    , Color
    ) where

import Data.Char (isDigit)

type Point = (Int, Int)
type Color = (Double, Double, Double)

splitSpaces :: String -> [String]
splitSpaces = words

cleanString :: String -> String
cleanString = filter (\c -> isDigit c || c == ',')

splitOnComma :: String -> [String]
splitOnComma [] = []
splitOnComma s =
    case break (== ',') s of
        (first, ',' : rest) -> first : splitOnComma rest
        (first, _)          -> [first]

parseTupleInt :: String -> (Int, Int)
parseTupleInt s =
    let clean = cleanString s
        [x, y] = splitOnComma clean
    in (read x, read y)

parseTupleDouble :: String -> (Double, Double, Double)
parseTupleDouble s =
    let clean = cleanString s
        [a, b, c] = splitOnComma clean
    in (read a, read b, read c)

parseLine :: String -> (Point, Color)
parseLine line =
    let ws = words line
    in case ws of
        [pStr, cStr] -> (parseTupleInt pStr, parseTupleDouble cStr)
        _ -> error "Malformed input line."

parseInput :: String -> [(Point, Color)]
parseInput = map parseLine . lines
