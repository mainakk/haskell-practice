{-# OPTIONS_GHC -fno-warn-warnings-deprecations -fno-warn-unused-binds #-}
import CodeWorld

main :: IO ()
main = exercise1

botCircle, topCircle :: Color -> Picture
botCircle c = colored c (translated 0 (-2.75) (solidCircle 1))
midCircle c = colored c (solidCircle 1)
topCircle c = colored c (translated 0   2.75  (solidCircle 1))

frame :: Picture
frame = rectangle 2.5 8

trafficLight :: Int -> Picture
trafficLight 1  = botCircle green & midCircle black  & topCircle black & frame
trafficLight 2  = botCircle black & midCircle yellow & topCircle black & frame
trafficLight 3  = botCircle black & midCircle black  & topCircle red   & frame
trafficLight 4  = botCircle black & midCircle yellow & topCircle red   & frame

trafficController :: Double -> Picture
trafficController t
  | round t `mod` 12 < 4  = trafficLight 1
  | round t `mod` 12 < 6  = trafficLight 2
  | round t `mod` 12 < 10 = trafficLight 3
  | otherwise             = trafficLight 4

trafficLightAnimation :: Double -> Picture
trafficLightAnimation = trafficController

main :: IO ()
main = animationOf trafficLightAnimation
