module Types.Utils where

class Downcast a b where
    downcast :: a -> b

