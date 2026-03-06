module Main (main) where

import Test.Hspec
import qualified Data.Vector.Sized as V
import Foreign
import Foreign.C.String
import Foreign.C.Types
import Foreign.Marshal.Alloc (free)

import Hesimp.Piece
import Hesimp.Move
import Hesimp.Board
import Hesimp.Game
import Hesimp.FFI

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
    describe "checkmate detection" $ do
        it "detects Fool's mate (mate in 2 moves)" $ do
            let gs0 = initialGameState
                gsFools = playMoves gs0
                    [ "f2f3"  -- White
                    , "e7e5"  -- Black
                    , "g2g4"  -- White
                    , "d8h4"  -- Black delivers mate
                    ]
            isCheckmate gsFools `shouldBe` True
            isStalemate gsFools `shouldBe` False

    describe "stalemate detection" $ do
        it "detects a simple KQ vs K stalemate for Black" $ do
            let gs = stalematePositionBlackToMove
            isStalemate gs `shouldBe` True
            isCheckmate gs `shouldBe` False

        it "initial position is neither mate nor stalemate" $ do
            let gs = initialGameState
            isCheckmate gs `shouldBe` False
            isStalemate gs `shouldBe` False

    describe "FFI bridge" $ do
        it "creates, logs moves and frees a game handle" $ do
            h <- hesimp_new_game

            withCString "e2e4" $ \cMove -> do
                r <- hesimp_try_move h cMove
                r `shouldBe` (1 :: CInt)

            withCString "e7e5" $ \cMove -> do
                r <- hesimp_try_move h cMove
                r `shouldBe` (1 :: CInt)

            cstr <- hesimp_get_moves_log h
            logStr <- peekCString cstr
            logStr `shouldBe` "e2e4\ne7e5\n"
            free cstr
            hesimp_free_game h

        it "accepts legal move and rejects illegal/invalid moves via FFI" $ do
            h <- hesimp_new_game

            withCString "e2e4" $ \cMove -> do
                r <- hesimp_try_move h cMove
                r `shouldBe` (1 :: CInt)

            -- Illegal move (same side tries to move twice in a row)
            withCString "e2e4" $ \cMove -> do
                r <- hesimp_try_move h cMove
                r `shouldBe` (0 :: CInt)

            -- Invalid format
            withCString "abcd" $ \cMove -> do
                r <- hesimp_try_move h cMove
                r `shouldBe` (-1 :: CInt)

            hesimp_free_game h

playMoves :: GameState -> [String] -> GameState
playMoves = foldl step
  where
    step gs strMove =
        case parseMove strMove of
            Nothing -> error ("Invalid move string in test: " ++ strMove)
            Just m ->
                case tryMove gs m of
                    Left err  -> error ("Illegal move in test: " ++ strMove ++ " (" ++ show err ++ ")")
                    Right gs' -> gs'

stalematePositionBlackToMove :: GameState
stalematePositionBlackToMove =
    let startBoard = createInitialBoard
        clearBoard = V.map (V.map clearCell) startBoard

        bkPos = expectPos "h8"
        wqPos = expectPos "f7"
        wkPos = expectPos "g6"

        board1 = placePiece clearBoard bkPos (Piece Black King)
        board2 = placePiece board1     wqPos (Piece White Queen)
        board3 = placePiece board2     wkPos (Piece White King)

        boardWithAttacks = calculateAttacks board3
        whiteInCheck     = kingAttacked boardWithAttacks White
        blackInCheck     = kingAttacked boardWithAttacks Black
    in GameState
        { gameTurn      = Black
        , gameScoreW    = 0
        , gameScoreB    = 0
        , gameBoard     = boardWithAttacks
        , gameWhiteCCK  = False
        , gameWhiteCCQ  = False
        , gameBlackCCK  = False
        , gameBlackCCQ  = False
        , gameWhiteKCH  = whiteInCheck
        , gameBlackKCH  = blackInCheck
        , gameEnPassant = Nothing
        , gameMoves     = []
        }
  where
    clearCell :: Cell -> Cell
    clearCell cell =
        cell { cellPiece = Nothing
             , cellAttackedByWhite = False
             , cellAttackedByBlack = False
             }

    placePiece :: Board -> Pos -> Piece -> Board
    placePiece board pos piece =
        V.map (V.map setIfPos) board
      where
        setIfPos cell
          | cellPos cell == pos = cell { cellPiece = Just piece }
          | otherwise           = cell

    expectPos :: String -> Pos
    expectPos s =
        case parsePosStr s of
            Just p  -> p
            Nothing -> error ("Invalid position string in test: " ++ s)

