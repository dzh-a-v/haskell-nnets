module Types 
  ( Neuron(..)
  , Network(..)
  , TrainingExample(..)
) where

data Neuron =
  { weights :: [Double]
  , bias   :: Double
  } deriving Show

data Network =
  { hidden1   :: Neuron
  , hidden2   :: Neuron
  , outNeuron :: Neuron
  } deriving Show

data TrainingExample =
  { inputs :: [Double]
  , target :: Double
  } deriving Show