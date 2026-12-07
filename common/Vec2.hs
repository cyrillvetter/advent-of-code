{-# OPTIONS_GHC -Wno-orphans #-}
module Vec2 where

type Vec2 = (Int, Int)

instance (Num a, Num b) => Num (a, b) where
    (a, b) + (c, d) = (a + c, b + d)
    (a, b) - (c, d) = (a - c, b - d)
    (a, b) * (c, d) = (a * c, b * d)
    negate (a, b)   = (negate a, negate b)
    abs (a, b)      = (abs a, abs b)
    signum (a, b)   = (signum a, signum b)
    fromInteger n   = (fromInteger n, fromInteger n)

infixl 7 `divT`

divT :: (Integral a, Integral b) => (a, b) -> (a, b) -> (a, b)
divT (a, b) (c, d) = (a `div` c, b `div` d)
