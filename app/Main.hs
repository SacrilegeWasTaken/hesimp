module Main (main) where

import System.IO (hFlush, stdout)

import Types.Piece (Color(..), nextColor)
import Types.Move (parseMove)
import Types.Game
    ( GameState
    , initialGameState
    , tryMove
    , renderGame
    , isCheckmate
    , isStalemate
    , gameTurn
    )

main :: IO ()
main = gameLoop initialGameState

gameLoop :: GameState -> IO ()
gameLoop gs = do
    putStrLn (renderGame gs)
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
            [] -> gameLoop gs
            ["quit"] -> putStrLn "Goodbye."
            [mvStr]  -> handleMove mvStr
            _ -> do
                putStrLn "Enter a move in the form e2e4 or 'quit'."
                gameLoop gs
  where
    handleMove mvStr =
        case parseMove mvStr of
            Nothing -> do
                putStrLn "Invalid move format. Use something like e2e4."
                gameLoop gs
            Just mv ->
                case tryMove gs mv of
                    Left err -> do
                        putStrLn ("Illegal move: " ++ show err)
                        gameLoop gs
                    Right gs' ->
                        gameLoop gs'

promptFor :: Color -> String
promptFor White = "White to move (e.g. e2e4, 'quit' to exit): "
promptFor Black = "Black to move (e.g. e7e5, 'quit' to exit): "

