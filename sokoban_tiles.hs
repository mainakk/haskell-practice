{-# LANGUAGE OverloadedStrings #-}
import CodeWorld

wall, ground, storage, box, outside :: Picture
data Tile = Wall | Ground | Storage | Box | Outside
drawTile :: Tile -> Picture
data Coord = C Integer Integer
drawTileAt :: Coord -> Picture
maze :: Coord -> Tile
pictureOfMaze :: Picture
draw21times :: (Integer -> Picture) -> Picture

wall = colored gray (solidRectangle 1 1)
ground = colored yellow (solidRectangle 1 1)
storage = colored black (solidCircle 0.4) & colored yellow (solidRectangle 1 1)
box = colored brown (solidRectangle 1 1)
outside = colored green (solidRectangle 1 1)

drawTile Wall = wall
drawTile Ground = ground
drawTile Storage = storage
drawTile Box = box
drawTile Outside = outside

maze (C x y)
  | abs x > 4  || abs y > 4  = Outside
  | abs x == 4 || abs y == 4 = Wall
  | x ==  2 && y <= 0        = Wall
  | x ==  3 && y <= 0        = Storage
  | x >= -2 && y == 0        = Box
  | otherwise                = Ground

drawTileAt (C x y) = translated (fromIntegral x) (fromIntegral y) (drawTile (maze (C x y)))

draw21times something = go (-10)
  where
    go 11 = blank
    go n = something n & go (n + 1)

pictureOfMaze = draw21times (\x -> draw21times (\y -> drawTileAt (C x y)))

data Direction = R | U | L | D

initialCoord :: Coord
initialCoord = C 0 0

atCoord :: Coord -> Picture -> Picture
atCoord (C x y) pic = translated (fromIntegral x) (fromIntegral y) pic

adjacentCoords :: Direction -> Coord -> Coord
adjacentCoords R (C x y) = C (x + 1) y
adjacentCoords U (C x y) = C x (y + 1)
adjacentCoords L (C x y) = C (x - 1) y
adjacentCoords D (C x y) = C x (y - 1)

someCoord :: Coord
someCoord = adjacentCoords U (adjacentCoords U (adjacentCoords L initialCoord))

handleEvent :: Event -> Coord -> Coord
handleEvent (KeyPress key) c
  | key == "Right" = adjacentCoords R c
  | key == "Up" = adjacentCoords U c
  | key == "Left" = adjacentCoords L c
  | key == "Down" = adjacentCoords D c
  | otherwise = c
handleEvent _ c = c

drawState :: Coord -> Picture
drawState c = atCoord c pictureOfMaze

main :: IO ()
main = activityOf initialCoord handleEvent drawState
