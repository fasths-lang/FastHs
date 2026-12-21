module Main where
lane :: Int -> World -> Int
lane = _primitive "fast.channelLane"
main :: IO ()
main = printInt (lane 1 World)
