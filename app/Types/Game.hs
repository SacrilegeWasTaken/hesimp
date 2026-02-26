module Types.Game where

import Types.Board
import Types.Piece
import Types.Move

import Data.Maybe (isJust, fromMaybe)


data GameState = GameState { 
    gameTurn      :: Color, 
    gameScoreW    :: Int,
    gameScoreB    :: Int,
    gameBoard     :: Board,
    gameWhiteCCK  :: Bool, -- White can castle kingside
    gameWhiteCCQ  :: Bool, -- White can castle queenside
    gameBlackCCK  :: Bool, -- Black can castle kingside
    gameBlackCCQ  :: Bool, -- Black can castle queenside
    gameEnPassant :: Maybe Pos
} deriving (Show)

tryMove :: GameState -> Move -> Either MoveError GameState
tryMove gameState move =
    let
        board = gameBoard gameState
        from_cell = getCell board (from move)
        to_cell = getCell board (to move)
        from_piece = cellPiece from_cell
        to_piece = cellPiece to_cell
    in
        undefined

validatePath :: IntoMove a => Board -> a -> Bool
validatePath board move
  | fromPos == toPos = True
  | otherwise = go (step fromPos)
  where
    Move fromPos toPos = intoMove move
    dx = signum (px toPos - px fromPos)  
    dy = signum (py toPos - py fromPos)
    step pos = fromMaybe pos (parsePos (px pos + dx) (py pos + dy))

    go pos
      | pos == toPos = True
      | isJust (cellPiece (getCell board pos)) = False
      | otherwise = go (step pos)
