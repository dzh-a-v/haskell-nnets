module Loss 
  ( averageLoss
  ) where

import Types
import Forward

lossOne :: Network -> TrainingExample -> Double
lossOne net trainex = 0.5 * (targett - prediction) * (targett - prediction)
  where targett = target trainex
        prediction = forward net (inputs trainex)

averageLoss :: Network -> [TrainingExample] -> Double
averageLoss net xs = sum (map (lossOne net) xs) / fromIntegral (length xs)