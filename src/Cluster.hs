{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-BAR-4-1-compressor-oleg.semikopenko
-- File description:
-- Cluster
-}

module Cluster
    ( assignToClusters
    ) where

import Control.Parallel.Strategies (parMap, rseq)
import KMeans (nearestCentroid)
import Parser (Point, Color)
import qualified Data.Map.Strict as Map

assignToClusters :: [Color] -> [(Point, Color)] -> [[(Point, Color)]]
assignToClusters centroids pointsWithColors =
    let colors = map snd pointsWithColors
        assignments = parMap rseq (nearestCentroid centroids) colors
    in groupByAssignment assignments pointsWithColors

groupByAssignment :: (Ord k) => [k] -> [a] -> [[a]]
groupByAssignment keys xs =
    Map.elems $ Map.fromListWith (++) (zip keys (map (:[]) xs))
