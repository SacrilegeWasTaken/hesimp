module Types where

import Data.Vector

data GameState = GameState
{ turn      :: Color
, board     :: Board
, canCaste  :: (Bool, Bool)
, enPassant :: Maybe Pos
} deriving (Show)
