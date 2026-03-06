module Main (main) where

import System.IO (hFlush, stdout)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)

import Hesimp.Piece (Color(..), nextColor)
import Hesimp.Move (parseMove)
import Hesimp.Game
    ( GameState
    , initialGameState
    , tryMove
    , renderGame
    , isCheckmate
    , isStalemate
    , gameTurn
    )

main :: IO ()
main = do
    now <- getCurrentTime
    gameLoop initialGameState 0 0 now

gameLoop :: GameState -> Integer -> Integer -> UTCTime -> IO ()
gameLoop gs whiteMs blackMs lastTurnStart = do
    putStrLn (renderGame gs)
    putStrLn ("Time: White " ++ prettyMs whiteMs
           ++ " | Black " ++ prettyMs blackMs)
    if isCheckmate gs then do
        putStrLn $
            "Checkmate. " ++ show (nextColor (gameTurn gs)) ++ " win."
    else if isStalemate gs then do
        putStrLn "Stalemate. Draw."
    else do
        putStr (promptFor (gameTurn gs))
        hFlush stdout
        line <- getLine
        case words line of
            [] -> gameLoop gs whiteMs blackMs lastTurnStart
            ["quit"] -> putStrLn "Goodbye."
            [mvStr]  -> handleMove mvStr
            _ -> do
                putStrLn "Enter a move in the form e2e4 or 'quit'."
                gameLoop gs whiteMs blackMs lastTurnStart
  where
    handleMove mvStr =
        case parseMove mvStr of
            Nothing -> do
                putStrLn "Invalid move format. Use something like e2e4."
                gameLoop gs whiteMs blackMs lastTurnStart
            Just mv ->
                case tryMove gs mv of
                    Left err -> do
                        putStrLn ("Illegal move: " ++ show err)
                        gameLoop gs whiteMs blackMs lastTurnStart
                    Right gs' -> do
                        now <- getCurrentTime
                        let elapsedMs =
                                floor (diffUTCTime now lastTurnStart * 1000)
                            (whiteMs', blackMs') =
                                case gameTurn gs of
                                    White -> (whiteMs + elapsedMs, blackMs)
                                    Black -> (whiteMs, blackMs + elapsedMs)
                        gameLoop gs' whiteMs' blackMs' now

promptFor :: Color -> String
promptFor White = "White to move (e.g. e2e4, 'quit' to exit): "
promptFor Black = "Black to move (e.g. e7e5, 'quit' to exit): "

prettyMs :: Integer -> String
prettyMs totalMs =
    let totalSec = totalMs `div` 1000
        mins     = totalSec `div` 60
        secs     = totalSec `mod` 60
    in pad mins ++ ":" ++ pad secs
  where
    pad n
      | n < 10    = '0' : show n
      | otherwise = show n

