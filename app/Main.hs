module Main(main) where

import Game.Loop
import Chess.Types
import Chess.Funcs

main :: IO ()
main = do
    let board = createBoard
    printBoard White board

    -- Мы обрабатываем результат хода ПЕРЕД тем, как идти дальше
    case makeMove "e2e4" board of
        Left err -> do
            putStrLn $ "Ошибка хода: " ++ show err
            -- В случае ошибки мы просто выходим или рисуем старую доску
        Right newBoard -> do
            putStrLn "Ход сделан успешно!"
            printBoard Black newBoard
