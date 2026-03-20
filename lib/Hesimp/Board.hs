{-# LANGUAGE DataKinds #-}
module Hesimp.Board(getCell, createInitialBoard, Cell(..), Board, (!), (!?), calculateAttacks, getPieceAttackedCells) where

import GHC.TypeNats (KnownNat)
import qualified Data.Vector.Sized as V
import Data.Maybe (fromJust)
import Data.Finite (packFinite)
import Hesimp.Piece
import Hesimp.Move
import Hesimp.Utils(Downcast(..))
import Data.Maybe (catMaybes)



unsafeIndex :: forall n a. KnownNat n => V.Vector n a -> Int -> a
unsafeIndex v i = V.index v (fromJust (packFinite (toInteger i)))

safeIndex :: forall n a. KnownNat n => V.Vector n a -> Int -> Maybe a
safeIndex v i = if i >= 0 && i < fromIntegral (V.length v) then Just (unsafeIndex v i) else Nothing

(!) :: KnownNat n => V.Vector n a -> Int -> a
(!) = unsafeIndex

(!?) :: KnownNat n => V.Vector n a -> Int -> Maybe a
(!?) = safeIndex




data Cell = Cell { 
    cellPiece :: Maybe Piece,
    cellAttackedByWhite :: Bool,
    cellAttackedByBlack :: Bool,
    cellPos :: Pos
} deriving (Eq, Show)

newtype CellWithPiece = CellWithPiece Cell

mkCellWithPiece :: Cell -> Maybe CellWithPiece
mkCellWithPiece cell = case cellPiece cell of
    Nothing -> Nothing
    Just(_) -> Just $ CellWithPiece cell

instance Downcast CellWithPiece Cell where
    downcast (CellWithPiece cell) = cell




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
    x = Hesimp.Move.px pos
    y = Hesimp.Move.py pos

resetAttacks :: Board -> Board
resetAttacks board = V.map (V.map resetCell) board
  where
    -- Record Update Syntax. Cell copy with updated fields.
    resetCell cell = cell 
        { cellAttackedByWhite = False
        , cellAttackedByBlack = False 
        }

calculateAttacks :: Board -> Board
calculateAttacks board = 
    -- All cells into a single list
    let allCells = concatMap V.toList (V.toList board)
        -- Filter only those with pieces and wrap them in CellWithPiece for type safety
        pieceCells = catMaybes [mkCellWithPiece c | c <- allCells]
        -- Previous attacks are irrelevant, so we start with a clean board
        cleanBoard = resetAttacks board 
    in 
        -- Apply attack updates for each piece cell, folding over the board to accumulate changes
        foldl (updateAttacksFromCell board) cleanBoard pieceCells

updateAttacksFromCell :: Board -> Board -> CellWithPiece -> Board
updateAttacksFromCell sourceBoard board cellWithPiece = 
    let 
        innerCell = downcast cellWithPiece
        color = pieceColor $ fromJust $ cellPiece innerCell

        attackedPositions = getPieceAttackedCells sourceBoard cellWithPiece
        
        updateCell :: Cell -> Cell
        updateCell c = 
            if cellPos c `elem` attackedPositions
            then case color of
                White -> c { cellAttackedByWhite = True }
                Black -> c { cellAttackedByBlack = True }
            else c
    in 
        V.map (V.map updateCell) board

getPieceAttackedCells :: Board -> CellWithPiece -> [Pos]
getPieceAttackedCells board cell = 
    let
        piece = fromJust (cellPiece (downcast cell))
        piece_type = pieceType piece
        color = pieceColor piece
        cell_pos = cellPos (downcast cell)
        mkOffset :: Int -> Int -> Maybe Pos
        mkOffset dx dy = parsePos (px cell_pos + dx) (py cell_pos + dy)
    in
        case piece_type of
            Pawn ->
                let pawnOffsets = case color of
                        White -> [(1, 1), (-1, 1)]
                        Black -> [(1, -1), (-1, -1)]
                in unwrapMaybeList
                    [ mkOffset dx dy
                    | (dx, dy) <- pawnOffsets
                    ]
            Knight ->
                let knightOffsets =
                        [ (2, 1), (2, -1), (-2, 1), (-2, -1)
                        , (1, 2), (1, -2), (-1, 2), (-1, -2)
                        ]
                in unwrapMaybeList
                    [ mkOffset dx dy
                    | (dx, dy) <- knightOffsets
                    ]
            Bishop ->
                slidingAttacks board cell_pos
                    [ (1, 1), (1, -1), (-1, 1), (-1, -1) ]
            Rook ->
                slidingAttacks board cell_pos
                    [ (1, 0), (-1, 0), (0, 1), (0, -1) ]
            Queen ->
                slidingAttacks board cell_pos
                    [ (1, 1), (1, -1), (-1, 1), (-1, -1)
                    , (1, 0), (-1, 0), (0, 1), (0, -1)
                    ]
            King ->
                unwrapMaybeList
                    [ mkOffset dx dy
                    | dx <- [-1..1]
                    , dy <- [-1..1]
                    , (dx /= 0 || dy /= 0)
                    ]
    where
        unwrapMaybeList :: [Maybe a] -> [a]
        unwrapMaybeList = foldr (\x acc -> case x of
            Just val -> val : acc
            Nothing -> acc) []

slidingAttacks :: Board -> Pos -> [(Int, Int)] -> [Pos]
slidingAttacks board start dirs =
    concatMap (ray start) dirs
  where
    ray :: Pos -> (Int, Int) -> [Pos]
    ray pos (dx, dy) =
        case parsePos (px pos + dx) (py pos + dy) of
            Nothing -> []
            Just nextPos ->
                case cellPiece (getCell board nextPos) of
                    Nothing -> nextPos : ray nextPos (dx, dy)
                    Just _  -> [nextPos]

