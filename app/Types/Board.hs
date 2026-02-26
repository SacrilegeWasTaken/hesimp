{-# LANGUAGE DataKinds #-}
module Types.Board(getCell, createInitialBoard, Cell(..), Board, (!)) where

import GHC.TypeNats (KnownNat)
import qualified Data.Vector.Sized as V
import Data.Maybe (fromJust)
import Data.Finite (packFinite)
import Types.Piece
import Types.Move

unsafeIndex :: forall n a. KnownNat n => V.Vector n a -> Int -> a
unsafeIndex v i = V.index v (fromJust (packFinite (toInteger i)))

(!) :: KnownNat n => V.Vector n a -> Int -> a
(!) = unsafeIndex

data Cell = Cell { 
    cellPiece :: Maybe Piece,
    cellAttackedByWhite :: Bool,
    cellAttackedByBlack :: Bool,
    cellPos :: Pos
} deriving (Show)

type Board = V.Vector 8 (V.Vector 8 Cell)

createEmptyRow :: Int -> V.Vector 8 Cell
createEmptyRow y = fromJust $ V.fromList [
    Cell Nothing False False (fromJust (parsePos x y))
    | x <- [0..7]
    ]

createPawnRow :: Color -> Int -> V.Vector 8 Cell
createPawnRow color y = fromJust $ V.fromList [
    Cell (Just (Piece color Pawn)) False False (fromJust (parsePos x y))
    | x <- [0..7]
    ]

createBackRow :: Color -> Int -> V.Vector 8 Cell
createBackRow color y = fromJust $ V.fromList [
    Cell (Just (Piece color Rook)) False False (fromJust (parsePos 0 y)),
    Cell (Just (Piece color Knight)) False False (fromJust (parsePos 1 y)),
    Cell (Just (Piece color Bishop)) False False (fromJust (parsePos 2 y)),
    Cell (Just (Piece color Queen)) False False (fromJust (parsePos 3 y)),
    Cell (Just (Piece color King)) False False (fromJust (parsePos 4 y)),
    Cell (Just (Piece color Bishop)) False False (fromJust (parsePos 5 y)),
    Cell (Just (Piece color Knight)) False False (fromJust (parsePos 6 y)),
    Cell (Just (Piece color Rook)) False False (fromJust (parsePos 7 y))
    ]

createInitialBoard :: Board
createInitialBoard = fromJust $ V.fromList [
    createBackRow White 0,
    createPawnRow White 1,
    createEmptyRow 2,
    createEmptyRow 3,
    createEmptyRow 4,
    createEmptyRow 5,
    createPawnRow Black 6,
    createBackRow Black 7
    ]
-- | SAFETY: `Pos` is guaranteed to be within bounds of the board
getCell :: Board -> Pos -> Cell
getCell board pos = (board ! y) ! x
  where
    x = Types.Move.px pos
    y = Types.Move.py pos

calculateAttacks :: Board -> Board
calculateAttacks board = undefined

-- SAFETY: `Cell` is guaranteed to contain a piece
getPieceAttackedCells :: Board -> Cell -> [Pos]
getPieceAttackedCells board cell = 
    let
        piece = fromJust (cellPiece cell)
        piece_color = pieceColor piece
        piece_type = pieceType piece
        cell_pos = cellPos cell
    in
        case piece_type of
            Pawn -> undefined
            Knight -> undefined
            Bishop -> undefined
            Rook -> undefined
            Queen -> undefined
            King -> undefined