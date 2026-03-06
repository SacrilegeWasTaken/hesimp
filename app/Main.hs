{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Monomer
import qualified Data.Text as T
import qualified Data.Vector.Sized as V

import Hesimp.Game (GameState(..), initialGameState, pieceToChar, gameBoard, gameTurn, isCheckmate, isStalemate)
import Hesimp.Board (Board, Cell(..))


data AppModel = AppModel
  { appGame :: GameState
  } deriving (Eq, Show)

data AppEvent
  = AppInit
  deriving (Eq, Show)

-- Board as list of rows, each row list of cells (row 0 = top, row 7 = bottom)
boardRows :: Board -> [[Cell]]
boardRows board = map V.toList (V.toList board)

cellWidget :: Int -> Int -> Cell -> WidgetNode AppModel AppEvent
cellWidget row col cell =
  box
    ( label (T.singleton pieceChar)
        `styleBasic` [ textSize 28 ]
    )
    `styleBasic` [ bgColor sqColor, width 52, height 52 ]
  where
    isLight = (row + col) `mod` 2 == 0
    sqColor = if isLight then wheat else saddleBrown
    pieceChar = case cellPiece cell of
      Nothing -> ' '
      Just p  -> pieceToChar p

chessBoard :: Board -> WidgetNode AppModel AppEvent
chessBoard board =
  vgrid
    [ hgrid
        [ cellWidget row col (rows !! row !! col)
        | col <- [0 .. 7]
        ]
    | row <- [0 .. 7]
    ]
  where
    rows = boardRows board

buildUI :: WidgetEnv AppModel AppEvent -> AppModel -> WidgetNode AppModel AppEvent
buildUI _ model =
  vstack
    [ label "Hesimp Chess" `styleBasic` [ textSize 20 ]
    , spacer
    , chessBoard (gameBoard (appGame model))
    , spacer
    , label (turnText (appGame model))
    ]

turnText :: GameState -> T.Text
turnText gs
  | isCheckmate gs = "Checkmate."
  | isStalemate gs = "Stalemate."
  | otherwise      = "Turn: " <> T.pack (show (gameTurn gs))

handleEvent
  :: WidgetEnv AppModel AppEvent
  -> WidgetNode AppModel AppEvent
  -> AppModel
  -> AppEvent
  -> [AppEventResponse AppModel AppEvent]
handleEvent _ _ model _ =
  [Model model]

main :: IO ()
main = do
  let model = AppModel { appGame = initialGameState }
  startApp model handleEvent buildUI
    [ appWindowTitle "Hesimp Chess"
    , appTheme darkTheme
    ]
