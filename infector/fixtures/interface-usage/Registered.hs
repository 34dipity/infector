module Registered (registered) where

import Helper (helper)

registered :: Int -> Int
registered = helper . helper
