{-# LANGUAGE ForeignFunctionInterface #-}

module Hesimp.FFI where

import Foreign
import Foreign.C.Types
import Foreign.C.String
import Data.IORef

import Hesimp.Game
import Hesimp.Move

data FFIState = FFIState
    { ffiGame      :: GameState
    , ffiLastError :: String
    }

type GameHandle = StablePtr (IORef FFIState)

foreign export ccall hesimp_new_game      :: IO GameHandle
foreign export ccall hesimp_free_game     :: GameHandle -> IO ()
foreign export ccall hesimp_reset_game    :: GameHandle -> IO ()
foreign export ccall hesimp_try_move      :: GameHandle -> CString -> IO CInt
foreign export ccall hesimp_get_moves_log :: GameHandle -> IO CString
foreign export ccall hesimp_get_last_error :: GameHandle -> IO CString
 
hesimp_new_game :: IO GameHandle
hesimp_new_game = do
    ref <- newIORef FFIState
        { ffiGame = initialGameState
        , ffiLastError = ""
        }
    newStablePtr ref

hesimp_free_game :: GameHandle -> IO ()
hesimp_free_game = freeStablePtr

hesimp_reset_game :: GameHandle -> IO ()
hesimp_reset_game h = do
    ref <- deRefStablePtr h
    writeIORef ref FFIState
        { ffiGame = initialGameState
        , ffiLastError = ""
        }

hesimp_try_move :: GameHandle -> CString -> IO CInt
hesimp_try_move h cstr = do
    ref <- deRefStablePtr h
    st  <- readIORef ref
    moveStr <- peekCString cstr
    case parseMove moveStr of
        Nothing -> do
            writeIORef ref st { ffiLastError = "Invalid move format. Use e2e4." }
            pure (-1) -- invalid format
        Just m ->
            case tryMove (ffiGame st) m of
                Left err -> do
                    writeIORef ref st { ffiLastError = show err }
                    pure 0  -- illegal move
                Right gs' -> do 
                    writeIORef ref st
                        { ffiGame = gs'
                        , ffiLastError = ""
                        }
                    pure 1  -- ok

hesimp_get_moves_log :: GameHandle -> IO CString
hesimp_get_moves_log h = do
    ref <- deRefStablePtr h
    st  <- readIORef ref
    let logStr = unlines (map moveToStr (gameMoves (ffiGame st)))
    newCString logStr

hesimp_get_last_error :: GameHandle -> IO CString
hesimp_get_last_error h = do
    ref <- deRefStablePtr h
    st  <- readIORef ref
    newCString (ffiLastError st)
