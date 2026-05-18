module Loss 
  (

  ) where

import Types

lossOne :: Network -> TrainingExample -> Double
lossOne net trainex = 0.5 * (target - prediction) * (target - prediction)
  where target = target trainex
        prediction = forward network input
        where input = input trainex

averageLoss :: Network -> [TrainingExample] -> Double
averageLoss net xs = sum (map (lossOne net) xs) / fromIntegral (length examples)