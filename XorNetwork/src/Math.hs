module Math
  ( sigmoid
  , sigmoid'
  , dot
  ) where

import Types

sigmoid :: Double -> Double
sigmoid z = 1 / (1 + exp (-z))

sigmoid' :: Double -> Double
sigmoid' a = a * (1 - a)

dot :: [Double] -> [Double] -> Double
dot xs ys = sum (zipWith (*) xs ys)