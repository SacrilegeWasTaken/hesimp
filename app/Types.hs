{-# LANGUAGE DataKinds #-}

module Types where

import qualified Data.Vector.Sized as V
import Data.Maybe (fromJust)




data GameState = GameState { 
    gameTurn      :: Color, 
    gameBoard     :: Board,
    gameWhiteCCK  :: Bool, -- White can castle kingside
    gameWhiteCCQ  :: Bool, -- White can castle queenside
    gameBlackCCK  :: Bool, -- Black can castle kingside
    gameBlackCCQ  :: Bool, -- Black can castle queenside
    gameEnPassant :: Maybe Pos
} deriving (Show)

data Color = White | Black
    deriving (Show, Eq)

data PieceType = Pawn | Knight | Bishop | Rook | Queen | King 
    deriving (Show, Eq)

data Piece = Piece { pieceColor :: Color, pieceType :: PieceType }
    deriving (Show)

data Cell = Cell { 
    cellPiece :: Maybe Piece,
    cellAttackedByWhite :: Bool,
    cellAttackedByBlack :: Bool
} deriving (Show)





type Board = V.Vector 8 (V.Vector 8 Cell)

createEmptyRow :: V.Vector 8 Cell
createEmptyRow = V.replicate (Cell Nothing False False)

createPawnRow :: Color -> V.Vector 8 Cell
createPawnRow color = V.replicate (Cell (Just (Piece color Pawn)) False False)

createBackRow :: Color -> V.Vector 8 Cell
createBackRow color = fromJust $ V.fromList [
    Cell (Just (Piece color Rook)) False False,
    Cell (Just (Piece color Knight)) False False,
    Cell (Just (Piece color Bishop)) False False,
    Cell (Just (Piece color Queen)) False False,
    Cell (Just (Piece color King)) False False,
    Cell (Just (Piece color Bishop)) False False,
    Cell (Just (Piece color Knight)) False False,
    Cell (Just (Piece color Rook)) False False
    ]

createInitialBoard :: Board
createInitialBoard = fromJust $ V.fromList [
    createBackRow White,
    createPawnRow White,
    createEmptyRow,
    createEmptyRow,
    createEmptyRow,
    createEmptyRow,
    createPawnRow Black,
    createBackRow Black
    ]



data Pos = Pos { x :: Int, y :: Int } 
    deriving (Show, Eq)

parsePos :: String -> Maybe Pos
parsePos [x, y]
    | x `elem` ['a'..'h'] && y `elem` ['1'..'8'] =
        Just $ Pos (fromEnum x - fromEnum 'a') (fromEnum y - fromEnum '1')
    | otherwise = Nothing
parsePos _ = Nothing




data Move = Move { from :: Pos, to :: Pos }
    deriving (Show, Eq)

parseMove :: String -> Maybe Move
parseMove [f1, f2, t1, t2] =
    case (parsePos [f1, f2], parsePos [t1, t2]) of
        (Just fromPos, Just toPos) -> Just $ Move fromPos toPos
        _ -> Nothing
parseMove _ = Nothing