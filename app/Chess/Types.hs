{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Chess.Types(pos, Position(..), Board, createBoard, getPiece, getSquare, parseMove, Error(..), Color(..), PieceType(..), Square(..), Piece(..)) where
import qualified Data.Vector as V

-- Must be Private
data Position = Position Int Int


pos :: (Int, Int) -> Maybe Position
pos (r, c)
    | valid = Just (Position r c)
    | otherwise = Nothing
    where
    valid = all (inRange 8) [r, c]


inRange :: Int -> Int -> Bool
inRange size x = x >= 0 && x < size


type Board = V.Vector (V.Vector Square)


safeIndex :: V.Vector a -> Int -> Maybe a
safeIndex v i
    | i >= 0 && i < V.length v = Just (v V.! i)
    | otherwise                = Nothing


getSquare :: Board -> (Int, Int) -> Either Error Square
getSquare b (r, c) =
    case safeIndex b r of
        Just row -> case safeIndex row c of
            Just sq -> Right sq
            Nothing -> Left InvalidPosition
        Nothing  -> Left InvalidPosition


data Error = InvalidPosition | InvalidMove
    deriving (Show, Eq, Enum)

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


getPiece :: Board -> (Int, Int) -> Either Error Piece
getPiece b p =
    case getSquare b p of
        Right sq -> case piece sq of
            Just pie -> Right pie
            Nothing  -> Left InvalidPosition
        Left err -> Left err


pawnRank :: Color -> V.Vector Square
pawnRank color = V.replicate 8 (Square Nothing (Just (Piece Pawn color)))

emptyRank :: V.Vector Square
emptyRank = V.replicate 8 (Square Nothing Nothing)

backRank :: Color -> V.Vector Square
backRank color = V.fromList
    [ Square Nothing (Just(Piece Rook color))
    , Square Nothing (Just(Piece Knight color))
    , Square Nothing (Just(Piece Bishop color))
    , Square Nothing (Just(Piece Queen color))
    , Square Nothing (Just(Piece King color))
    , Square Nothing (Just(Piece Bishop color))
    , Square Nothing (Just(Piece Knight color))
    , Square Nothing (Just(Piece Rook color))
    ]

createBoard :: Board
createBoard = V.fromList
    [ backRank White
    , pawnRank White
    , emptyRank
    , emptyRank
    , emptyRank
    , emptyRank
    , pawnRank Black
    , backRank Black
    ]

-- Parse a move like "e2e4" into a pair of Positions (from, to).
-- Files: a-h -> cols 0-7, Ranks: 1-8 -> rows 0-7
parseMove :: String -> Either Error (Position, Position)
parseMove s
    | length s /= 4 = Left InvalidMove
    | otherwise =
        case s of
            [f1, r1, f2, r2] ->
                case (fileToCol f1, rankToRow r1, fileToCol f2, rankToRow r2) of
                    (Just c1, Just row1, Just c2, Just row2) -> Right (Position row1 c1, Position row2 c2)
                    _ -> Left InvalidMove
            _ -> Left InvalidMove
  where
    fileToCol c
        | c >= 'a' && c <= 'h' = Just (fromEnum c - fromEnum 'a')
        | c >= 'A' && c <= 'H' = Just (fromEnum c - fromEnum 'A')
        | otherwise = Nothing
    rankToRow r
        | r >= '1' && r <= '8' = Just (fromEnum r - fromEnum '1')
        | otherwise = Nothing
