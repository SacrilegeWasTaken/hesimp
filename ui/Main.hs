{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Monomer

data AppModel = AppModel
  deriving (Eq, Show)

data AppEvent
  = AppInit
  deriving (Eq, Show)

buildUI :: WidgetEnv AppModel AppEvent -> AppModel -> WidgetNode AppModel AppEvent
buildUI _ _ =
  vstack
    [ label "Hesimp Chess"
    , spacer
    , label "Monomer UI prototype"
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
  startApp model handleEvent buildUI
    [ appWindowTitle "Hesimp Chess"
    , appTheme darkTheme
    ]

