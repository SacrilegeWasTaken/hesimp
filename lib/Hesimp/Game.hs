module Hesimp.Game
    ( GameState(..)
    , CastleSide(..)
    , CastleInfo(..)
    , initialGameState
    , renderGame
    , pieceToChar
    , legalMoves
    , hasAnyLegalMove
    , isCheckmate
    , isStalemate
    , tryMove
    , tryNormalMove
    , tryEnPassantMove
    , tryCastleMove
    , finalizeMove
    , executeMove
    , executeEnPassant
    , kingAttacked
    , findKingPos
    , isCastlingMove
    , isKingChecked
    , ensure
    , maybeToEither
    , isEnPassantCapture
    , validateMovePath
    , validateMoveSchema
    , bishopDirs
    , rookDirs
    , validatePawn
    , validateKnight
    , validateSliding
    , promoteIfNeeded
    , computeEnPassantSquare
    , updateCastlingRights
    , validateKing
    , isEmptySquare
    , isAttackedBy
    , hasRookAt
    , executeCastling
    , castleInfo
    , validateAndExecuteCastling
    ) where

import Hesimp.Board
import Hesimp.Piece
import Hesimp.Move

import Data.Maybe (isJust, fromMaybe, fromJust)
import qualified Data.Vector.Sized as V
import Data.List (find)


data GameState = GameState { 
    gameTurn      :: Color, 
    gameScoreW    :: Int,
    gameScoreB    :: Int,
    gameBoard     :: Board,
    gameWhiteCCK  :: Bool, -- White can castle kingside
    gameWhiteCCQ  :: Bool, -- White can castle queenside
    gameBlackCCK  :: Bool, -- Black can castle kingside
    gameBlackCCQ  :: Bool, -- Black can castle queenside
    gameWhiteKCH  :: Bool, -- White king checked
    gameBlackKCH  :: Bool, -- Black king checked
    gameEnPassant :: Maybe Pos,
    gameMoves     :: [Move]
} deriving (Eq, Show)

data CastleSide = CastleKingside | CastleQueenside

data CastleInfo = CastleInfo
    { castleSide         :: CastleSide
    , castleRookFrom     :: Pos
    , castleRookTo       :: Pos
    , castleEmptySquares :: [Pos]
    , castleSafeSquares  :: [Pos]
    }

initialGameState :: GameState
initialGameState =
    let board0        = createInitialBoard
        boardWithAtt  = calculateAttacks board0
        whiteInCheck  = kingAttacked boardWithAtt White
        blackInCheck  = kingAttacked boardWithAtt Black
    in GameState
        { gameTurn      = White
        , gameScoreW    = 0
        , gameScoreB    = 0
        , gameBoard     = boardWithAtt
        , gameWhiteCCK  = True
        , gameWhiteCCQ  = True
        , gameBlackCCK  = True
        , gameBlackCCQ  = True
        , gameWhiteKCH  = whiteInCheck
        , gameBlackKCH  = blackInCheck
        , gameEnPassant = Nothing
        , gameMoves     = []
        }

allBoardPositions :: [Pos]
allBoardPositions =
    [ fromJust (parsePos x y)
    | x <- [0..7]
    , y <- [0..7]
    ]

pieceToChar :: Piece -> Char
pieceToChar (Piece Black Pawn)   = '♙'
pieceToChar (Piece Black Knight) = '♘'
pieceToChar (Piece Black Bishop) = '♗'
pieceToChar (Piece Black Rook)   = '♖'
pieceToChar (Piece Black Queen)  = '♕'
pieceToChar (Piece Black King)   = '♔'
pieceToChar (Piece White Pawn)   = '♟'
pieceToChar (Piece White Knight) = '♞'
pieceToChar (Piece White Bishop) = '♝'
pieceToChar (Piece White Rook)   = '♜'
pieceToChar (Piece White Queen)  = '♛'
pieceToChar (Piece White King)   = '♚'

renderBoard :: Color -> Board -> String
renderBoard perspective board =
    unlines (map rankLine rankIndices ++ [fileLine])
  where
    (rankIndices, fileIndices, fileLabels) =
        case perspective of
            White -> ([7,6..0], [0..7], "abcdefgh")
            Black -> ([0..7], [7,6..0], "hgfedcba")

    rankLabel y = show (y + 1)

    rankLine y =
        let rowLabel = rankLabel y
            cells    = unwords [ [squareChar x y] | x <- fileIndices ]
        in rowLabel ++ " " ++ cells

    squareChar x y =
        case parsePos x y of
            Nothing  -> '?'
            Just pos ->
                case cellPiece (getCell board pos) of
                    Nothing -> '.'
                    Just p  -> pieceToChar p

    fileLine =
        "  " ++ unwords [ [f] | f <- fileLabels ]

renderGame :: GameState -> String
renderGame gs =
    let color    = gameTurn gs
        boardStr = renderBoard color (gameBoard gs)
        turnStr  = case color of
            White -> "White"
            Black -> "Black"
        scoreLine =
            "Score: White " ++ show (gameScoreW gs)
            ++ " - " ++ show (gameScoreB gs) ++ " Black"
        statusLine =
            if isCheckmate gs then
                "Checkmate. " ++ show (nextColor color) ++ " win."
            else if isStalemate gs then
                "Stalemate. Draw."
            else if isKingChecked gs color then
                turnStr ++ " are in check."
            else
                ""
    in boardStr
       ++ "\nTurn: " ++ turnStr
       ++ "\n" ++ scoreLine
       ++ if null statusLine then "" else "\n" ++ statusLine

legalMoves :: GameState -> [(Move, GameState)]
legalMoves gs =
    [ (m, gs')
    | fromPos <- allBoardPositions
    , toPos   <- allBoardPositions
    , fromPos /= toPos
    , let m = Move fromPos toPos
    , Right gs' <- [tryMove gs m]
    ]

hasAnyLegalMove :: GameState -> Bool
hasAnyLegalMove gs = not (null (legalMoves gs))

isCheckmate :: GameState -> Bool
isCheckmate gs =
    let color = gameTurn gs
    in isKingChecked gs color && not (hasAnyLegalMove gs)

isStalemate :: GameState -> Bool
isStalemate gs =
    let color = gameTurn gs
    in not (isKingChecked gs color) && not (hasAnyLegalMove gs)

tryMove :: GameState -> Move -> Either MoveError GameState
tryMove gs m = do
    let board   = gameBoard gs
        color   = gameTurn gs
        fromPos = from m
        piece   = cellPiece (getCell board fromPos)

    p <- maybeToEither NoPieceAtSource piece
    ensure (pieceColor p == color) NotPlayersTurn

    case pieceType p of
        King | isCastlingMove color (from m) (to m) ->
            tryCastleMove gs p m
        Pawn | isEnPassantCapture gs p m ->
            tryEnPassantMove gs p m
        _ ->
            tryNormalMove gs p m

tryNormalMove :: GameState -> Piece -> Move -> Either MoveError GameState
tryNormalMove gs p m = do
    let board = gameBoard gs
    -- normal move according to piece movement rules
    validateMoveSchema board p m
    let rawNextBoard = executeMove board m
    finalizeMove gs p m rawNextBoard

tryEnPassantMove :: GameState -> Piece -> Move -> Either MoveError GameState
tryEnPassantMove gs p m = do
    let board = gameBoard gs
        color = pieceColor p
    let rawNextBoard = executeEnPassant board color m
    finalizeMove gs p m rawNextBoard

tryCastleMove :: GameState -> Piece -> Move -> Either MoveError GameState
tryCastleMove gs p m = do
    rawNextBoard <- validateAndExecuteCastling gs p m
    finalizeMove gs p m rawNextBoard

finalizeMove :: GameState -> Piece -> Move -> Board -> Either MoveError GameState
finalizeMove gs p m rawNextBoard = do
    let promotedBoard    = promoteIfNeeded rawNextBoard p m
        boardWithAttacks = calculateAttacks promotedBoard
        whiteInCheck     = kingAttacked boardWithAttacks White
        blackInCheck     = kingAttacked boardWithAttacks Black
        moverColor       = gameTurn gs

    -- A move cannot leave the moving side's own king in check
    ensure (not $
        case moverColor of
            White -> whiteInCheck
            Black -> blackInCheck) KingInCheck

    let gs1 = gs
            { gameBoard    = boardWithAttacks
            , gameTurn     = nextColor moverColor
            , gameWhiteKCH = whiteInCheck
            , gameBlackKCH = blackInCheck
            , gameMoves    = gameMoves gs ++ [m]
            }
        gs2 = updateCastlingRights boardWithAttacks gs1
        gs3 = gs2
            { gameEnPassant = computeEnPassantSquare p m
            }
        gsFinal =
            if isCheckmate gs3
            then case nextColor moverColor of
                    White -> gs3 { gameScoreW = gameScoreW gs3 + 1 }
                    Black -> gs3 { gameScoreB = gameScoreB gs3 + 1 }
            else gs3
    return gsFinal

executeMove :: Board -> Move -> Board
executeMove board (Move fromPos toPos) =
    let movingPiece = cellPiece (getCell board fromPos)
        updateCell cell
          | cellPos cell == fromPos = cell { cellPiece = Nothing }
          | cellPos cell == toPos   = cell { cellPiece = movingPiece }
          | otherwise               = cell
    in V.map (V.map updateCell) board

executeEnPassant :: Board -> Color -> Move -> Board
executeEnPassant board color (Move fromPos toPos) =
    let forward = case color of
            White -> 1
            Black -> -1
        captureY =
            py toPos - forward
        capturePos =
            fromMaybe toPos (parsePos (px toPos) captureY)
        movingPiece = cellPiece (getCell board fromPos)
        updateCell cell
          | cellPos cell == fromPos    = cell { cellPiece = Nothing }
          | cellPos cell == capturePos = cell { cellPiece = Nothing }
          | cellPos cell == toPos      = cell { cellPiece = movingPiece }
          | otherwise                  = cell
    in V.map (V.map updateCell) board

kingAttacked :: Board -> Color -> Bool
kingAttacked board color =
    case findKingPos board color of
        Nothing   -> False
        Just kPos ->
            let cell = getCell board kPos
            in case color of
                White -> cellAttackedByBlack cell
                Black -> cellAttackedByWhite cell

findKingPos :: Board -> Color -> Maybe Pos
findKingPos board color =
    let allCells = concatMap V.toList (V.toList board)
    in fmap cellPos . find isKingCell $ allCells
  where
    isKingCell c =
        case cellPiece c of
            Just (Piece cColor King) -> cColor == color
            _                        -> False

isCastlingMove :: Color -> Pos -> Pos -> Bool
isCastlingMove color fromPos toPos =
    let fromX = px fromPos
        fromY = py fromPos
        toX   = px toPos
        toY   = py toPos
    in case color of
        White ->
            fromX == 4 && fromY == 0 && toY == 0 && abs (toX - fromX) == 2
        Black ->
            fromX == 4 && fromY == 7 && toY == 7 && abs (toX - fromX) == 2

isKingChecked :: GameState -> Color -> Bool
isKingChecked gs color = case color of
    White -> gameWhiteKCH gs
    Black -> gameBlackKCH gs 

ensure :: Bool -> MoveError -> Either MoveError ()
ensure True _ = Right ()
ensure False err = Left err

maybeToEither :: e -> Maybe a -> Either e a
maybeToEither _ (Just a) = Right a
maybeToEither e Nothing  = Left e

isEnPassantCapture :: GameState -> Piece -> Move -> Bool
isEnPassantCapture gs p (Move fromPos toPos) =
    pieceType p == Pawn &&
    case gameEnPassant gs of
        Just epPos | epPos == toPos ->
            let dx = px toPos - px fromPos
                dy = py toPos - py fromPos
                forward = case pieceColor p of
                    White -> 1
                    Black -> -1
                targetCell = getCell (gameBoard gs) toPos
            in abs dx == 1
               && dy == forward
               && case cellPiece targetCell of
                    Nothing -> True
                    _       -> False
        _ -> False

validateMovePath :: IntoMove a => Board -> a -> Bool
validateMovePath board move
  | fromPos == toPos = True
  | otherwise = go (step fromPos)
  where
    Move fromPos toPos = intoMove move
    dx = signum (px toPos - px fromPos)  
    dy = signum (py toPos - py fromPos)
    step pos = fromMaybe pos (parsePos (px pos + dx) (py pos + dy))

    go pos
      | pos == toPos = True
      | isJust (cellPiece (getCell board pos)) = False
      | otherwise = go (step pos)

validateMoveSchema :: Board -> Piece -> Move -> Either MoveError ()
validateMoveSchema board p move
    | not patternOk = Left InvalidMove
    | otherwise =
        case targetPiece of
            Just tp | pieceColor tp == pieceColor p -> Left InvalidMove
            _                                      -> Right ()
  where
    patternOk = case pieceType p of
        Pawn   -> validatePawn board (pieceColor p) move
        Knight -> validateKnight move
        Bishop -> validateSliding board move bishopDirs
        Rook   -> validateSliding board move rookDirs
        Queen  -> validateSliding board move (bishopDirs ++ rookDirs)
        King   -> validateKing move

    targetPiece = cellPiece (getCell board (to move))

bishopDirs :: [(Int, Int)]
bishopDirs =
    [ (1, 1), (1, -1), (-1, 1), (-1, -1) ]

rookDirs :: [(Int, Int)]
rookDirs =
    [ (1, 0), (-1, 0), (0, 1), (0, -1) ]

validatePawn :: Board -> Color -> Move -> Bool
validatePawn board color (Move fromPos toPos)
    -- single forward move into empty square
    | dx == 0 && dy == forward && isEmpty toPos = True
    -- double forward move from starting rank
    | dx == 0 && dy == 2 * forward
      && py fromPos == startRank
      && isEmpty toPos
      && maybe False isEmpty midPos = True
    -- diagonal capture
    | abs dx == 1 && dy == forward && isEnemy toPos = True
    | otherwise = False
  where
    dx = px toPos - px fromPos
    dy = py toPos - py fromPos
    forward = case color of
        White -> 1
        Black -> -1
    startRank = case color of
        White -> 1
        Black -> 6

    midPos =
        parsePos (px fromPos) (py fromPos + forward)

    isEmpty pos =
        case cellPiece (getCell board pos) of
            Nothing -> True
            _       -> False

    isEnemy pos =
        case cellPiece (getCell board pos) of
            Just q  -> pieceColor q /= color
            Nothing -> False

validateKnight :: Move -> Bool
validateKnight (Move fromPos toPos) =
    let dx = abs (px toPos - px fromPos)
        dy = abs (py toPos - py fromPos)
    in (dx == 1 && dy == 2) || (dx == 2 && dy == 1)

validateSliding :: Board -> Move -> [(Int, Int)] -> Bool
validateSliding board (Move fromPos toPos) directions
    | fromPos == toPos = False
    | (stepX, stepY) `elem` directions = pathClear fromPos
    | otherwise = False
  where
    dx = px toPos - px fromPos
    dy = py toPos - py fromPos
    stepX = signum dx
    stepY = signum dy

    nextPos pos = parsePos (px pos + stepX) (py pos + stepY)

    pathClear current =
        case nextPos current of
            Nothing -> False
            Just pos
                | pos == toPos -> True
                | isJust (cellPiece (getCell board pos)) -> False
                | otherwise -> pathClear pos

promoteIfNeeded :: Board -> Piece -> Move -> Board
promoteIfNeeded board p (Move _ toPos)
    | pieceType p /= Pawn = board
    | (pieceColor p == White && py toPos == 7)
      || (pieceColor p == Black && py toPos == 0) =
        V.map (V.map promoteCell) board
    | otherwise = board
  where
    promoteCell cell
      | cellPos cell == toPos =
            cell { cellPiece = Just (Piece (pieceColor p) Queen) }
      | otherwise = cell

computeEnPassantSquare :: Piece -> Move -> Maybe Pos
computeEnPassantSquare p (Move fromPos toPos)
    | pieceType p /= Pawn = Nothing
    | dx == 0
      && dy == 2 * forward
      && py fromPos == startRank =
        parsePos (px fromPos) (py fromPos + forward)
    | otherwise = Nothing
  where
    dx = px toPos - px fromPos
    dy = py toPos - py fromPos
    forward = case pieceColor p of
        White -> 1
        Black -> -1
    startRank = case pieceColor p of
        White -> 1
        Black -> 6

updateCastlingRights :: Board -> GameState -> GameState
updateCastlingRights board gs =
    gs
        { gameWhiteCCK = gameWhiteCCK gs && whiteKingOnStart && whiteRookKOnStart
        , gameWhiteCCQ = gameWhiteCCQ gs && whiteKingOnStart && whiteRookQOnStart
        , gameBlackCCK = gameBlackCCK gs && blackKingOnStart && blackRookKOnStart
        , gameBlackCCQ = gameBlackCCQ gs && blackKingOnStart && blackRookQOnStart
        }
  where
    whiteKingOnStart = hasPieceAt board White King 4 0
    whiteRookKOnStart = hasPieceAt board White Rook 7 0
    whiteRookQOnStart = hasPieceAt board White Rook 0 0

    blackKingOnStart = hasPieceAt board Black King 4 7
    blackRookKOnStart = hasPieceAt board Black Rook 7 7
    blackRookQOnStart = hasPieceAt board Black Rook 0 7

    hasPieceAt :: Board -> Color -> PieceType -> Int -> Int -> Bool
    hasPieceAt b clr pt x y =
        case parsePos x y of
            Nothing -> False
            Just pos ->
                case cellPiece (getCell b pos) of
                    Just (Piece c t) -> c == clr && t == pt
                    _                -> False

validateKing :: Move -> Bool
validateKing (Move fromPos toPos) =
    let dx = abs (px toPos - px fromPos)
        dy = abs (py toPos - py fromPos)
    in dx <= 1 && dy <= 1 && (dx /= 0 || dy /= 0) 

isEmptySquare :: Board -> Pos -> Bool
isEmptySquare board pos =
    case cellPiece (getCell board pos) of
        Nothing -> True
        _       -> False

isAttackedBy :: Color -> Board -> Pos -> Bool
isAttackedBy attacker board pos =
    let cell = getCell board pos
    in case attacker of
        White -> cellAttackedByWhite cell
        Black -> cellAttackedByBlack cell

hasRookAt :: Board -> Color -> Pos -> Bool
hasRookAt board clr pos =
    case cellPiece (getCell board pos) of
        Just (Piece c Rook) -> c == clr
        _                   -> False

executeCastling :: Board -> Pos -> Pos -> Pos -> Pos -> Board
executeCastling board kingFrom kingTo rookFrom rookTo =
    let movingKing = cellPiece (getCell board kingFrom)
        movingRook = cellPiece (getCell board rookFrom)
        updateCell cell
          | cellPos cell == kingFrom = cell { cellPiece = Nothing }
          | cellPos cell == rookFrom = cell { cellPiece = Nothing }
          | cellPos cell == kingTo   = cell { cellPiece = movingKing }
          | cellPos cell == rookTo   = cell { cellPiece = movingRook }
          | otherwise                = cell
    in V.map (V.map updateCell) board

castleInfo :: Color -> Pos -> Pos -> Maybe CastleInfo
castleInfo White fromPos toPos
    | px fromPos == 4, py fromPos == 0, py toPos == 0, px toPos == 6 = do
        rf <- parsePos 7 0
        rt <- parsePos 5 0
        f1 <- parsePos 5 0
        g1 <- parsePos 6 0
        pure CastleInfo
            { castleSide         = CastleKingside
            , castleRookFrom     = rf
            , castleRookTo       = rt
            , castleEmptySquares = [f1, g1]
            , castleSafeSquares  = [f1, g1]
            }
    | px fromPos == 4, py fromPos == 0, py toPos == 0, px toPos == 2 = do
        rf <- parsePos 0 0
        rt <- parsePos 3 0
        b1 <- parsePos 1 0
        c1 <- parsePos 2 0
        d1 <- parsePos 3 0
        pure CastleInfo
            { castleSide         = CastleQueenside
            , castleRookFrom     = rf
            , castleRookTo       = rt
            , castleEmptySquares = [b1, c1, d1]
            , castleSafeSquares  = [d1, c1]
            }
    | otherwise = Nothing
castleInfo Black fromPos toPos
    | px fromPos == 4, py fromPos == 7, py toPos == 7, px toPos == 6 = do
        rf <- parsePos 7 7
        rt <- parsePos 5 7
        f8 <- parsePos 5 7
        g8 <- parsePos 6 7
        pure CastleInfo
            { castleSide         = CastleKingside
            , castleRookFrom     = rf
            , castleRookTo       = rt
            , castleEmptySquares = [f8, g8]
            , castleSafeSquares  = [f8, g8]
            }
    | px fromPos == 4, py fromPos == 7, py toPos == 7, px toPos == 2 = do
        rf <- parsePos 0 7
        rt <- parsePos 3 7
        b8 <- parsePos 1 7
        c8 <- parsePos 2 7
        d8 <- parsePos 3 7
        pure CastleInfo
            { castleSide         = CastleQueenside
            , castleRookFrom     = rf
            , castleRookTo       = rt
            , castleEmptySquares = [b8, c8, d8]
            , castleSafeSquares  = [d8, c8]
            }
    | otherwise = Nothing

validateAndExecuteCastling :: GameState -> Piece -> Move -> Either MoveError Board
validateAndExecuteCastling gs p (Move fromPos toPos) = do
    let color    = pieceColor p
        board    = gameBoard gs
        atkBoard = calculateAttacks board
        enemy    = nextColor color

    info <- maybe (Left InvalidMove) Right (castleInfo color fromPos toPos)

    -- check that castling right is still available
    let hasRight = case (color, castleSide info) of
            (White, CastleKingside)  -> gameWhiteCCK gs
            (White, CastleQueenside) -> gameWhiteCCQ gs
            (Black, CastleKingside)  -> gameBlackCCK gs
            (Black, CastleQueenside) -> gameBlackCCQ gs
    ensure hasRight InvalidMove

    -- the king must not be in check before castling
    ensure (not (isKingChecked gs color)) KingInCheck

    -- squares between king and rook must be empty
    ensure (all (isEmptySquare board) (castleEmptySquares info)) PathBlocked

    -- squares the king passes through must not be attacked
    ensure (all (not . isAttackedBy enemy atkBoard) (castleSafeSquares info)) KingInCheck

    -- there must really be a rook of the correct color on the rook start square
    ensure (hasRookAt board color (castleRookFrom info)) InvalidMove

    let rawNextBoard = executeCastling
            board
            fromPos
            toPos
            (castleRookFrom info)
            (castleRookTo info)
    return rawNextBoard

