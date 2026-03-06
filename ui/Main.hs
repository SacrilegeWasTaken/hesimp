{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Monomer
import qualified Data.Text as T

import Types.Game

data AppModel = AppModel
  { appGame :: GameState
  } deriving (Eq, Show)

data AppEvent
  = AppInit
  deriving (Eq, Show)

buildUI :: WidgetEnv AppModel AppEvent -> AppModel -> WidgetNode AppModel AppEvent
buildUI _ model =
  vstack
    [ label "Hesimp Chess"
    , spacer
    , label "Current position:"
    , spacer
    , label (T.pack (renderGame (appGame model)))
    ]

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
  let model = AppModel
        { appGame = initialGameState
        }
  startApp model handleEvent buildUI
    [ appWindowTitle "Hesimp Chess"
    , appTheme darkTheme
    ]


