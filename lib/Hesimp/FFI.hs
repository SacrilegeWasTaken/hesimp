{-# LANGUAGE ForeignFunctionInterface #-}

module Hesimp.FFI where

import Foreign
import Foreign.C.Types
import Foreign.C.String
import Data.IORef

import Hesimp.Game
import Hesimp.Move

type GameHandle = StablePtr (IORef GameState)

foreign export ccall hesimp_new_game      :: IO GameHandle
foreign export ccall hesimp_free_game     :: GameHandle -> IO ()
foreign export ccall hesimp_try_move      :: GameHandle -> CString -> IO CInt
foreign export ccall hesimp_get_moves_log :: GameHandle -> IO CString
 
hesimp_new_game :: IO GameHandle
hesimp_new_game = do
    ref <- newIORef initialGameState
    newStablePtr ref

hesimp_free_game :: GameHandle -> IO ()
hesimp_free_game = freeStablePtr

hesimp_try_move :: GameHandle -> CString -> IO CInt
hesimp_try_move h cstr = do
    ref <- deRefStablePtr h
    gs  <- readIORef ref
    moveStr <- peekCString cstr
    case parseMove moveStr of
        Nothing ->
            pure (-1) -- invalid format
        Just m ->
            case tryMove gs m of
                Left _ ->
                    pure 0  -- illegal move
                Right gs' -> do 
                    writeIORef ref gs'
                    pure 1  -- ok

hesimp_get_moves_log :: GameHandle -> IO CString
hesimp_get_moves_log h = do
    ref <- deRefStablePtr h
    gs  <- readIORef ref
    let logStr = unlines (map moveToStr (gameMoves gs))
    newCString logStr

