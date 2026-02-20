module Chess.Funcs where

import Chess.Types
import qualified Data.Vector as V


type Pos = (Int, Int)


positionToPos :: Position -> Pos
positionToPos (Position r c) = (r, c)


checkSquareAttacked :: Board -> Pos -> Either Error Bool
checkSquareAttacked b p =
    case getSquare b p of
        Right sq -> case attackedBy sq of
            Just _ -> Right True
            Nothing -> Right False
        Left _ -> Left InvalidPosition


movePieceUnchecked :: Board -> Pos -> Pos -> Board
movePieceUnchecked board (fr, fc) (tr, tc) =
    let
        srcRow = board V.! fr
        srcSq  = srcRow V.! fc
        tgtRow = board V.! tr
        tgtSq  = tgtRow V.! tc

        movingPiece = piece srcSq

        newTgtSq = tgtSq { piece = movingPiece }

        newSrcSq = srcSq { piece = Nothing }

        newBoard = board
            V.//    [(fr, srcRow V.// [(fc, newSrcSq)])
                    , (tr, tgtRow V.// [(tc, newTgtSq)])
                    ]
    in newBoard


makeMove :: String -> Board -> Either Error Board
makeMove m b = case parseMove m of
    Left err     -> Left err
    Right (f, t) -> Right (movePieceUnchecked b (positionToPos f) (positionToPos t))
