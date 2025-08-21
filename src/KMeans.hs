{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-BAR-4-1-compressor-oleg.semikopenko
-- File description:
-- KMeans
-}

module KMeans
    ( kmeans
    , nearestCentroid
    ) where

import Parser (Color)

import System.Random (randomRs, newStdGen)
import Control.Parallel.Strategies (parMap, rseq)
import Data.List (nub, maximum, minimumBy)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map

kmeans :: Double -> Int -> [Color] -> IO [Color]
kmeans l n colors = do
    initialCentroids <- initializeCentroids n colors
    return $ converge l initialCentroids colors

converge :: Double -> [Color] -> [Color] -> [Color]
converge l centroids colors =
    let newCentroids = step colors centroids
    in if converged l centroids newCentroids
        then newCentroids
        else converge l newCentroids colors

step :: [Color] -> [Color] -> [Color]
step colors centroids =
    let assignments = parMap rseq (nearestCentroid centroids) colors
        clusters = groupByAssignment assignments colors
        newCentroids = zipWith 
            (\oldC cluster -> if null cluster then oldC else meanColor cluster) 
            centroids 
            clusters
    in newCentroids

updateCentroid :: Color -> [Color] -> Color
updateCentroid oldC cluster = if null cluster then oldC else meanColor cluster

converged :: Double -> [Color] -> [Color] -> Bool
converged l old new = all (\(c1, c2) -> distance c1 c2 <= l) (zip old new)

initializeCentroids :: Int -> [Color] -> IO [Color]
initializeCentroids n colors =
    let uniqueColors = nub colors
    in if length uniqueColors < n
        then error "Not enough unique colors"
        else do
            gen <- newStdGen
            let indices = take n $ randomRs (0, length uniqueColors - 1) gen
            return $ map (uniqueColors !!) (nub indices)

nearestCentroid :: [Color] -> Color -> Int
nearestCentroid centroids color =
    fst $ minimumBy (comparing snd) $
        zip [0..] $
        map (distanceSq color) centroids

distanceSq :: Color -> Color -> Double
distanceSq (r1, g1, b1) (r2, g2, b2) =
    (r1 - r2)^2 + (g1 - g2)^2 + (b1 - b2)^2

distance :: Color -> Color -> Double
distance c1 c2 = sqrt (distanceSq c1 c2)

meanColor :: [Color] -> Color
meanColor [] = error "Empty cluster"
meanColor cs =
    let (rs, gs, bs) = unzip3 cs
        avg xs = sum xs / fromIntegral (length xs)
    in (avg rs, avg gs, avg bs)

groupByAssignment :: (Ord k) => [k] -> [a] -> [[a]]
groupByAssignment keys xs =
    Map.elems $ Map.fromListWith (++) (zip keys (map (:[]) xs))
