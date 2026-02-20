module Game.Loop where

import qualified Data.Vector as V

import Chess.Types


pieceChar :: Maybe Piece -> Char
pieceChar Nothing = '.'
pieceChar (Just p) =
    case pieceColor p of
        White -> case pieceType p of
            Pawn -> '♟'
            Knight -> '♞'
            Bishop -> '♝'
            Rook -> '♜'
            Queen -> '♛'
            King -> '♚'
        Black -> case pieceType p of
            Pawn -> '♙'
            Knight -> '♘'
            Bishop -> '♗'
            Rook -> '♖'
            Queen -> '♕'
            King -> '♔'


renderRank :: V.Vector Square -> Bool -> [Char]
renderRank row mirrorFiles =
    let squares = V.toList row
        chars = map (pieceChar . piece) squares
    in if mirrorFiles then reverse chars else chars


printBoardWhite :: Board -> IO ()
printBoardWhite board = do
    let rankIndices = [7,6..0]
    mapM_ (printRank False) rankIndices
    putStrLn $ "  " ++ fileLabel False
  where
    printRank :: Bool -> Int -> IO ()
    printRank mirrorFiles idx = do
        let row = board V.! idx
            chars = renderRank row mirrorFiles
            rowStr = unwords $ map (:[]) chars
            rankNum = show (idx + 1)
        putStrLn $ rankNum ++ " " ++ rowStr

    fileLabel :: Bool -> String
    fileLabel mirrorFiles =
        let files = ["a","b","c","d","e","f","g","h"]
        in unwords (if mirrorFiles then reverse files else files)


printBoardBlack :: Board -> IO ()
printBoardBlack board = do
    let rankIndices = [0..7]
    mapM_ (printRank True) rankIndices
    putStrLn $ "  " ++ fileLabel True
  where
    printRank :: Bool -> Int -> IO ()
    printRank mirrorFiles idx = do
        let row = board V.! idx
            chars = renderRank row mirrorFiles
            rowStr = unwords $ map (:[]) chars
            -- show actual chess rank number (1..8)
            rankNum = show (idx + 1)
        putStrLn $ rankNum ++ " " ++ rowStr

    fileLabel :: Bool -> String
    fileLabel mirrorFiles =
        let files = ["a","b","c","d","e","f","g","h"]
        in unwords (if mirrorFiles then reverse files else files)


printBoard :: Color -> Board -> IO ()
printBoard color board =
    if show color == "White" then printBoardWhite board else printBoardBlack board
