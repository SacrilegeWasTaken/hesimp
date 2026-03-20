{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import qualified Data.Text as T
import Monomer hiding (Move)

import Hesimp.Board (Cell(..), getCell)
import Hesimp.Game
  ( GameState(..)
  , gameBoard
  , gameTurn
  , initialGameState
  , isCheckmate
  , isStalemate
  , pieceToChar
  , tryMove
  )
import Hesimp.Move (Move(..), Pos, moveToStr, parsePos)
import Hesimp.Piece (Color(..), Piece(..), PieceType(..), pieceColor)

data AppModel = AppModel
  { appGame :: GameState
  , appSelected :: Maybe Pos
  , appStatus :: T.Text
  , appWhiteMs :: Integer
  , appBlackMs :: Integer
  , appLastTick :: UTCTime
  } deriving (Eq, Show)

data AppEvent
  = AppInit
  | AppTick UTCTime
  | CellPressed Int Int
  | RestartGame
  deriving (Eq, Show)

boardSize :: Double
boardSize = 640

cellSize :: Double
cellSize = boardSize / 8

tickTask :: IO AppEvent
tickTask = do
  threadDelay 1000000
  AppTick <$> getCurrentTime

buildUI :: WidgetEnv AppModel AppEvent -> AppModel -> WidgetNode AppModel AppEvent
buildUI _ model =
  hstack
    [ boardWidget model
    , filler
    , sidePanel model
    ]
    `styleBasic`
      [ bgColor (rgbHex "#262421")
      , padding 16
      ]

boardWidget :: AppModel -> WidgetNode AppModel AppEvent
boardWidget model =
  vstack
    [ hstack
        [ cellWidget model row col
        | col <- [0 .. 7]
        ]
    | row <- [0 .. 7]
    ]
    `styleBasic`
      [ width boardSize
      , height boardSize
      , radius 6
      ]

cellWidget :: AppModel -> Int -> Int -> WidgetNode AppModel AppEvent
cellWidget model row col =
  button pieceTxt (CellPressed row col)
    `styleBasic`
      [ width cellSize
      , height cellSize
      , bgColor squareColor
      , textCenter
      , textMiddle
      , textSize 38
      , textColor pieceColorUI
      , radius 0
      , border 0 transparent
      , padding 0
      ]
    `styleHover`
      [ bgColor squareColor
      , border 0 transparent
      ]
    `styleFocus`
      [ bgColor squareColor
      , border 0 transparent
      ]
  where
    boardY = 7 - row
    pos = parsePos col boardY
    cell = maybe (error "invalid board coordinates") (getCell (gameBoard (appGame model))) pos
    pieceTxt = maybe " " (T.singleton . pieceToChar) (cellPiece cell)
    pieceColorUI =
      case cellPiece cell of
        Just (Piece White _) -> rgbHex "#F4F4F4"
        Just (Piece Black _) -> rgbHex "#101010"
        Nothing -> transparent
    squareColor
      | selectedSquare = rgbHex "#D8A54A"
      | isLight = rgbHex "#F0D9B5"
      | otherwise = rgbHex "#B58863"
    isLight = (row + col) `mod` 2 == 0
    selectedSquare =
      case (appSelected model, pos) of
        (Just p1, Just p2) -> p1 == p2
        _ -> False

sidePanel :: AppModel -> WidgetNode AppModel AppEvent
sidePanel model =
  vstack
    [ label "Hesimp Chess" `styleBasic` [textSize 28, textColor (rgbHex "#F5F5F5")]
    , spacer
    , infoCard "Turn" (T.pack (show (gameTurn (appGame model))))
    , spacer
    , infoCard "Match Score" matchScoreText
    , infoCard "Material" materialText
    , spacer
    , infoCard "White Timer" (prettyMs (appWhiteMs model))
    , infoCard "Black Timer" (prettyMs (appBlackMs model))
    , spacer
    , infoCard "Status" (turnStatus model)
    , spacer
    , button "Restart" RestartGame
      `styleBasic`
        [ bgColor (rgbHex "#5C944D")
        , textColor white
        , textSize 16
        , radius 6
        , paddingV 8
        ]
    , spacer
    , label "Move Log" `styleBasic` [textSize 18, textColor (rgbHex "#E6E6E6")]
    , moveLogWidget (gameMoves (appGame model))
    ]
    `styleBasic`
      [ width 380
      , height boardSize
      , padding 16
      , bgColor (rgbHex "#312E2B")
      , radius 8
      ]
  where
    matchScoreText =
      T.pack ("White " <> show (gameScoreW (appGame model)) <> " : " <> show (gameScoreB (appGame model)) <> " Black")
    materialText =
      let (wPts, bPts) = materialScore (appGame model)
      in T.pack ("White " <> show wPts <> " : " <> show bPts <> " Black")

infoCard :: T.Text -> T.Text -> WidgetNode s e
infoCard titleText valueText =
  vstack
    [ label titleText `styleBasic` [textSize 13, textColor (rgbHex "#BEB8AF")]
    , label valueText `styleBasic` [textSize 18, textColor white]
    ]
    `styleBasic`
      [ paddingV 8
      , paddingH 10
      , bgColor (rgbHex "#3B3835")
      , radius 6
      ]

moveLogWidget :: [Move] -> WidgetNode s e
moveLogWidget moves =
  vscroll $
    vstack
      [ label entry `styleBasic` [textSize 14, textColor (rgbHex "#EFE9DD")]
      | entry <- formatMoves moves
      ]
      `styleBasic` [padding 8]
    `styleBasic`
      [ bgColor (rgbHex "#201E1B")
      , radius 6
      , height 220
      ]

formatMoves :: [Move] -> [T.Text]
formatMoves [] = ["No moves yet"]
formatMoves moves = map toEntry (zip [1 :: Int ..] (pairs moves))
  where
    pairs [] = []
    pairs [w] = [(w, Nothing)]
    pairs (w:b:rest) = (w, Just b) : pairs rest
    toEntry (idx, (wMove, mbBMove)) =
      case mbBMove of
        Nothing -> T.pack (show idx <> ". " <> moveToStr wMove)
        Just bMove -> T.pack (show idx <> ". " <> moveToStr wMove <> "  " <> moveToStr bMove)

turnStatus :: AppModel -> T.Text
turnStatus model
  | isCheckmate gs = "Checkmate."
  | isStalemate gs = "Stalemate."
  | otherwise = appStatus model
  where
    gs = appGame model

handleEvent
  :: WidgetEnv AppModel AppEvent
  -> WidgetNode AppModel AppEvent
  -> AppModel
  -> AppEvent
  -> [AppEventResponse AppModel AppEvent]
handleEvent _ _ model evt = case evt of
  AppInit ->
    [ Model model
    , Task tickTask
    ]
  AppTick now ->
    let elapsedMs = max 0 (floor (diffUTCTime now (appLastTick model) * 1000))
        gameOver = isCheckmate (appGame model) || isStalemate (appGame model)
        (newWhiteMs, newBlackMs)
          | gameOver = (appWhiteMs model, appBlackMs model)
          | gameTurn (appGame model) == White = (appWhiteMs model + elapsedMs, appBlackMs model)
          | otherwise = (appWhiteMs model, appBlackMs model + elapsedMs)
        updated = model
          { appWhiteMs = newWhiteMs
          , appBlackMs = newBlackMs
          , appLastTick = now
          }
    in
      [ Model updated
      , Task tickTask
      ]
  CellPressed row col ->
    case parsePos col (7 - row) of
      Nothing -> [Model model]
      Just targetPos -> handleCellClick model targetPos
  RestartGame ->
    [Model (resetModel (appLastTick model))]

handleCellClick :: AppModel -> Pos -> [AppEventResponse AppModel AppEvent]
handleCellClick model targetPos =
  case appSelected model of
    Nothing ->
      if isOwnPiece (appGame model) targetPos
        then [Model model { appSelected = Just targetPos, appStatus = "Piece selected" }]
        else [Model model { appStatus = "Select your own piece first" }]
    Just fromPos
      | fromPos == targetPos ->
          [Model model { appSelected = Nothing, appStatus = "Selection cleared" }]
      | otherwise ->
          case tryMove (appGame model) (Move fromPos targetPos) of
            Right gs' ->
              let moveTxt = T.pack (moveToStr (Move fromPos targetPos))
               in [Model model
                    { appGame = gs'
                    , appSelected = Nothing
                    , appStatus = "Played: " <> moveTxt
                    }]
            Left moveErr ->
              if isOwnPiece (appGame model) targetPos
                then [Model model
                        { appSelected = Just targetPos
                        , appStatus = "Switched selection"
                        }]
                else [Model model
                        { appStatus = "Illegal move: " <> T.pack (show moveErr)
                        }]

isOwnPiece :: GameState -> Pos -> Bool
isOwnPiece gs pos =
  case cellPiece (getCell (gameBoard gs) pos) of
    Nothing -> False
    Just piece -> pieceColor piece == gameTurn gs

prettyMs :: Integer -> T.Text
prettyMs totalMs =
  let totalSec = totalMs `div` 1000
      mins = totalSec `div` 60
      secs = totalSec `mod` 60
      pad n
        | n < 10 = "0" <> show n
        | otherwise = show n
   in T.pack (pad mins <> ":" <> pad secs)

materialScore :: GameState -> (Int, Int)
materialScore gs = foldr addPiece (0, 0) allPieces
  where
    allPieces =
      [ piece
      | x <- [0..7]
      , y <- [0..7]
      , Just pos <- [parsePos x y]
      , Just piece <- [cellPiece (getCell (gameBoard gs) pos)]
      ]
    addPiece piece (wAcc, bAcc) =
      let v = pieceValue (pieceType piece)
      in case pieceColor piece of
          White -> (wAcc + v, bAcc)
          Black -> (wAcc, bAcc + v)

pieceValue :: PieceType -> Int
pieceValue pType = case pType of
  Pawn -> 1
  Knight -> 3
  Bishop -> 3
  Rook -> 5
  Queen -> 9
  King -> 0

resetModel :: UTCTime -> AppModel
resetModel now =
  AppModel
    { appGame = initialGameState
    , appSelected = Nothing
    , appStatus = "Game restarted"
    , appWhiteMs = 0
    , appBlackMs = 0
    , appLastTick = now
    }

main :: IO ()
main = do
  now <- getCurrentTime
  let model = (resetModel now) { appStatus = "Click piece, then destination" }
  startApp model handleEvent buildUI
    [ appWindowTitle "Hesimp Chess"
    , appTheme darkTheme
    , appFontDef "Regular" "/Users/vietnamveteran/Projects/Haskell/hesimp/resources/ui.ttf"
    , appWindowResizable False
    , appWindowState (MainWindowNormal (1080, 700))
    , appInitEvent AppInit
    ]
