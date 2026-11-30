module Signal (Signal (..), describe) where

import Data.Kind (Type)

type Signal :: Type
data Signal = Stop | Caution | Go

describe :: Signal -> String
describe Stop = "stop"
describe Caution = "slow"
describe Go = "go"
