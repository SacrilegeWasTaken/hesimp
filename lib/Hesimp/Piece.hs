module Hesimp.Piece
    ( Color(..)
    , nextColor
    , PieceType(..)
    , Piece(..)
    ) where



data Color = White | Black
    deriving (Show, Eq)

nextColor :: Color -> Color
nextColor White = Black
nextColor Black = White

data PieceType = Pawn | Knight | Bishop | Rook | Queen | King 
    deriving (Show, Eq)

data Piece = Piece { pieceColor :: Color, pieceType :: PieceType }
    deriving (Eq, Show)

