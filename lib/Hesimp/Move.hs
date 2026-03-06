module Hesimp.Move(
    Pos, px, py, 
    parseMove, MoveError(..), Move(..), 
    parsePos, parsePosStr,
    StraightMove, DiagonalMove,
    parseStraightMove, parseDiagonalMove,
    IntoMove(..), posSum, posDiff,
    posToStr, moveToStr
) where



import Hesimp.Utils(Downcast(..))
import Data.Char (chr)

data MoveError
    = NoPieceAtSource
    | NotPlayersTurn
    | PathBlocked
    | KingInCheck
    | InvalidMove
    deriving (Show, Eq)



data Pos = Pos Int Int
    deriving (Show, Eq)

posSum :: Pos -> Pos -> Maybe Pos
posSum (Pos x1 y1) (Pos x2 y2) = parsePos (x1 + x2) (y1 + y2)

posDiff :: Pos -> Pos -> Maybe Pos
posDiff (Pos x1 y1) (Pos x2 y2) = parsePos (x1 - x2) (y1 - y2)

px :: Pos -> Int
px (Pos x _) = x

py :: Pos -> Int
py (Pos _ y) = y

parsePos :: Int -> Int -> Maybe Pos
parsePos x y
    | x >= 0 && x < 8 && y >= 0 && y < 8 = Just (Pos x y)
    | otherwise = Nothing

parsePosStr :: String -> Maybe Pos
parsePosStr [x, y]
    | x `elem` ['a'..'h'] && y `elem` ['1'..'8'] =
        Just $ Pos (fromEnum x - fromEnum 'a') (fromEnum y - fromEnum '1')
    | otherwise = Nothing
parsePosStr _ = Nothing



data Move = Move { from :: Pos, to :: Pos }
    deriving (Show, Eq)

posToStr :: Pos -> String
posToStr (Pos x y) =
    [ fileChar, rankChar ]
  where
    fileChar = chr (fromEnum 'a' + x)
    rankChar = chr (fromEnum '1' + y)

moveToStr :: Move -> String
moveToStr (Move fromPos toPos) = posToStr fromPos ++ posToStr toPos

parseMove :: String -> Maybe Move
parseMove [f1, f2, t1, t2] =
    case (parsePosStr [f1, f2], parsePosStr [t1, t2]) of
        (Just fromPos, Just toPos) -> Just $ Move fromPos toPos
        _ -> Nothing
parseMove _ = Nothing



class IntoMove a where
    intoMove :: a -> Move



newtype StraightMove = StraightMove Move
    deriving (Show, Eq)

instance Downcast StraightMove Move where
    downcast (StraightMove m) = m

parseStraightMove :: Move -> Maybe StraightMove
parseStraightMove (Move fromPos toPos) 
    | px fromPos == px toPos || py fromPos == py toPos = Just (StraightMove (Move fromPos toPos))
    | otherwise = Nothing

instance IntoMove StraightMove where
    intoMove = downcast



newtype DiagonalMove = DiagonalMove Move
    deriving (Show, Eq)

instance Downcast DiagonalMove Move where
    downcast (DiagonalMove m) = m

parseDiagonalMove :: Move -> Maybe DiagonalMove
parseDiagonalMove (Move fromPos toPos)
    | abs (px toPos - px fromPos) == abs (py toPos - py fromPos) = Just (DiagonalMove (Move fromPos toPos))
    | otherwise = Nothing

instance IntoMove DiagonalMove where
    intoMove = downcast

