{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
module Extra where

instance Num a => Num (a, a) where
    (a, b) + (c, d) = (a + c, b + d)
    (-) = undefined
    (*) = undefined
    negate = undefined
    abs = undefined
    signum = undefined
    fromInteger = undefined
    