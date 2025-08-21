{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-BAR-4-1-compressor-oleg.semikopenko
-- File description:
-- Main
-}

module Main where

import Options.Applicative
import System.IO (hPutStrLn, stderr)
import System.Exit (exitWith, ExitCode(ExitFailure))
import Control.Exception (catch, IOException)
import Control.Monad (when)
import Parser (parseInput, Point, Color)
import KMeans (kmeans)
import Cluster (assignToClusters)
import System.Environment (getArgs)

data Args = Args
    { nClusters :: Int
    , convergenceLimit :: Double
    , inputFile :: FilePath
    } deriving Show

usageMsg :: String
usageMsg = "USAGE: ./imageCompressor -n N -l L -f F\n\n" ++
            "    N    number of colors in the final image\n" ++
            "    L    convergence limit\n" ++
            "    F    path to the file containing the colors of the pixels"

opts :: ParserInfo Args
opts = info (argsParser <**> helper)
    ( fullDesc
    <> progDesc "Image Compressor"
    <> header "A parallel K-Means image compressor" )

runApp :: IO ()
runApp = do
    args <- execParser opts
    validateArgs args
    processFile args

main :: IO ()
main = do
    argsList <- getArgs
    if null argsList
        then hPutStrLn stderr usageMsg >> exitWith (ExitFailure 84)
        else runApp

exitWithError :: String -> IO ()
exitWithError msg = hPutStrLn stderr msg >> exitWith (ExitFailure 84)

argsParser :: Parser Args
argsParser = Args <$> parseN <*> parseL <*> parseFile

parseN :: Parser Int
parseN = option auto
    ( long "n"
    <> short 'n'
    <> metavar "N"
    <> help "Number of colors in the final image" )

parseL :: Parser Double
parseL = option auto
    ( long "l"
    <> short 'l'
    <> metavar "L"
    <> help "Convergence limit" )

parseFile :: Parser FilePath
parseFile = strOption
    ( long "file"
    <> short 'f'
    <> metavar "F"
    <> help "Path to the input file" )

validateArgs :: Args -> IO ()
validateArgs args =
    when (nClusters args <= 0) (exitWithError "Error: N must be positive") >>
    when (convergenceLimit args <= 0)
        (exitWithError "Error: L must be positive")

processFile :: Args -> IO ()
processFile args = do
    pts <- parseColorsFromFile (inputFile args)
    centroids <- kmeans (convergenceLimit args) (nClusters args) (map snd pts)
    let clusters = assignToClusters centroids pts
    printClusters (zip centroids clusters)

printClusters :: [(Color, [(Point, Color)])] -> IO ()
printClusters clusters = mapM_ printCluster clusters

printCluster :: (Color, [(Point, Color)]) -> IO ()
printCluster (centroid, pts) =
    putStrLn "--" >>
    putStrLn (formatColor centroid) >>
    putStrLn "-" >>
    mapM_ (putStrLn . formatPoint) pts

formatColor :: Color -> String
formatColor (r, g, b) =
    "(" ++ show (round r) ++ "," ++ show (round g) ++ "," ++
    show (round b) ++ ")"

formatPoint :: (Point, Color) -> String
formatPoint ((x, y), col) = 
    "(" ++ show x ++ "," ++ show y ++ ") " ++ formatColor col

parseColorsFromFile :: FilePath -> IO [(Point, Color)]
parseColorsFromFile path = do
    contents <- readFileWithErrorHandling path
    parseContents contents

readFileWithErrorHandling :: FilePath -> IO String
readFileWithErrorHandling path =
    readFile path `catch` handleFileError

handleFileError :: IOException -> IO a
handleFileError e =
    exitWithError ("Error reading file: " ++ show e) >> undefined

parseContents :: String -> IO [(Point, Color)]
parseContents contents = return (parseInput contents)
