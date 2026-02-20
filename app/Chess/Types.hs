{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Chess.Types where
import qualified Data.Vector.Sized as V

data Position = Position Int Int

pos :: (Int, Int) -> Maybe Position
pos (r, c)
    | valid = Just (Position r c)
    | otherwise = Nothing
    where
    valid = all (inRange 8) [r, c]




newtype Board = V.Vector 8 (V.Vector 8 Square)

data Color = White | Black
    deriving (Show, Eq, Enum)

data PieceType = Pawn | Knight | Bishop | Rook | Queen | King
    deriving (Show, Eq, Enum)


data Piece = Piece
    { pieceType  :: PieceType
    , pieceColor :: Color
    } deriving (Show, Eq)

data Square = Square
    { attackedBy :: Maybe Piece
    , piece      :: Maybe Piece
    } deriving (Show, Eq)


getPiece :: Board -> (Int, Int) -> Maybe Piece
getPiece b f =
