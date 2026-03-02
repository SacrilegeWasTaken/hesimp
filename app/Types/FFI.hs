{-# LANGUAGE ForeignFunctionInterface #-}

module Types.FFI where

import Foreign
import Foreign.C.Types
import Foreign.C.String

import Types.Game
import Types.Move

type GameHandle = StablePtr GameState

foreign export ccall hesimp_new_game  :: IO GameHandle
foreign export ccall hesimp_free_game :: GameHandle -> IO ()
foreign export ccall hesimp_try_move  :: GameHandle -> CString -> IO CInt
foreign export ccall hesimp_render    :: GameHandle -> IO CString

hesimp_new_game :: IO GameHandle
hesimp_new_game = newStablePtr initialGameState

hesimp_free_game :: GameHandle -> IO ()
hesimp_free_game = freeStablePtr

hesimp_try_move :: GameHandle -> CString -> IO CInt
hesimp_try_move h cstr = do
    gs <- deRefStablePtr h
    moveStr <- peekCString cstr
    case parseMove moveStr of
        Nothing ->
            pure (-1) -- invalid format
        Just m ->
            case tryMove gs m of
                Left _ ->
                    pure 0  -- illegal move
                Right gs' -> do
                    freeStablePtr h
                    newStablePtr gs' >>= \_ -> pure ()
                    pure 1  -- ok

hesimp_render :: GameHandle -> IO CString
hesimp_render h = do
    gs <- deRefStablePtr h
    newCString (renderGame gs)

