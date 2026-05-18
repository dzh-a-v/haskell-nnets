module Dataset 
  ( xorData
  , randomNetwork
  ) where

import Types
import Control.Monad (replicateM)
import System.Random (randomRIO)

xorData :: [TrainingExample]
xorData =
  [ TrainingExample [0, 0] 0
  , TrainingExample [0, 1] 1
  , TrainingExample [1, 0] 1
  , TrainingExample [1, 1] 0
  ]
 
randomWeight :: IO Double
randomWeight = randomRIO (-1, 1)

randomNeuron :: Int -> IO Neuron
randomNeuron inputCount =
  replicateM inputCount randomWeight >>= \ws ->
  randomWeight >>= \b ->
  pure (Neuron ws b)

randomNetwork :: IO Network
randomNetwork =
  randomNeuron 2 >>= \h1 ->
  randomNeuron 2 >>= \h2 ->
  randomNeuron 2 >>= \o ->
  pure (Network h1 h2 o)