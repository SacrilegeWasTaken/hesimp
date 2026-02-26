module Types.Move(
    Pos, px, py, 
    parseMove, MoveError(..), Move(..), 
    parsePos, parsePosStr,
    StraightMove, DiagonalMove,
    parseStraightMove, parseDiagonalMove,
    IntoMove(..)
) where

data MoveError = NoPieceAtSource | NotPlayersTurn | PathBlocked | KingInCheck
    deriving (Show, Eq)



data Pos = Pos Int Int
    deriving (Show, Eq)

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

parseMove :: String -> Maybe Move
parseMove [f1, f2, t1, t2] =
    case (parsePosStr [f1, f2], parsePosStr [t1, t2]) of
        (Just fromPos, Just toPos) -> Just $ Move fromPos toPos
        _ -> Nothing
parseMove _ = Nothing



newtype StraightMove = StraightMove Move
    deriving (Show, Eq)

newtype DiagonalMove = DiagonalMove Move
    deriving (Show, Eq)

parseStraightMove :: Move -> Maybe StraightMove
parseStraightMove (Move fromPos toPos) 
    | px fromPos == px toPos || py fromPos == py toPos = Just (StraightMove (Move fromPos toPos))
    | otherwise = Nothing

parseDiagonalMove :: Move -> Maybe DiagonalMove
parseDiagonalMove (Move fromPos toPos)
    | abs (px toPos - px fromPos) == abs (py toPos - py fromPos) = Just (DiagonalMove (Move fromPos toPos))
    | otherwise = Nothing

class IntoMove a where
    intoMove :: a -> Move

instance IntoMove StraightMove where
    intoMove (StraightMove m) = m

instance IntoMove DiagonalMove where
    intoMove (DiagonalMove m) = m