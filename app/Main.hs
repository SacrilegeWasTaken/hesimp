module Main(main) where

import Game.Loop
import Chess.Types
import Chess.Funcs (movePieceUnchecked)

main :: IO ()
main = do
    let board = createBoard
    printBoard White board
    printBoard Black board
