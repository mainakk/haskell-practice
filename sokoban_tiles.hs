{-# LANGUAGE OverloadedStrings #-}
import CodeWorld

wall, ground, storage, box, outside, player :: Picture
data Tile = Wall | Ground | Storage | Box | Player | Outside deriving (Enum, Eq)
drawTile :: Tile -> Picture
data Coord = C Integer Integer
drawTileAt :: Coord -> Coord -> Picture
maze :: Coord -> Coord -> Tile
pictureOfMaze :: Coord -> Picture
draw21times :: (Integer -> Picture) -> Picture

wall = colored gray (solidRectangle 1 1)
ground = colored yellow (solidRectangle 1 1)
storage = colored black (solidCircle 0.4) & colored yellow (solidRectangle 1 1)
box = colored brown (solidRectangle 1 1)
player = colored blue (thickCircle 0.1 0.4) & colored yellow (solidRectangle 1 1)
outside = colored green (solidRectangle 1 1)

drawTile Wall = wall
drawTile Ground = ground
drawTile Storage = storage
drawTile Box = box
drawTile Player = player
drawTile Outside = outside

maze (C x y) (C px py)
  | x == px && y == py       = Player
  | abs x > 4  || abs y > 4  = Outside
  | abs x == 4 || abs y == 4 = Wall
  | x ==  2 && y <= 0        = Wall
  | x ==  3 && y <= 0        = Storage
  | x >= -2 && y == 0        = Box
  | otherwise                = Ground

drawTileAt (C x y) playerCoord = translated (fromIntegral x) (fromIntegral y) (drawTile (maze (C x y) playerCoord))

draw21times something = go (-10)
  where
    go 11 = blank
    go n = something n & go (n + 1)

pictureOfMaze playerCoord = draw21times (\x -> draw21times (\y -> drawTileAt (C x y) playerCoord))

data Direction = R | U | L | D

initialCoord :: Coord
initialCoord = C (-1) 2

atCoord :: Coord -> Picture -> Picture
atCoord (C x y) pic = translated (fromIntegral x) (fromIntegral y) pic

adjacentCoords :: Direction -> Coord -> Coord
adjacentCoords R (C x y) = C (x + 1) y
adjacentCoords U (C x y) = C x (y + 1)
adjacentCoords L (C x y) = C (x - 1) y
adjacentCoords D (C x y) = C x (y - 1)

restrictedMovement :: Coord -> Coord -> Coord
restrictedMovement currentCoord newCoord
  | maze newCoord currentCoord == Player  = currentCoord
  | maze newCoord currentCoord == Outside = currentCoord
  | maze newCoord currentCoord == Wall    = currentCoord
  | maze newCoord currentCoord == Storage = newCoord
  | maze newCoord currentCoord == Box     = currentCoord
  | maze newCoord currentCoord == Ground  = newCoord

handleEvent :: Event -> Coord -> Coord
handleEvent (KeyPress key) c
  | key == "Right" = restrictedMovement c (adjacentCoords R c)
  | key == "Up"    = restrictedMovement c (adjacentCoords U c)
  | key == "Left"  = restrictedMovement c (adjacentCoords L c)
  | key == "Down"  = restrictedMovement c (adjacentCoords D c)
  | otherwise      = c
handleEvent _ c = c

main :: IO ()
main = activityOf initialCoord handleEvent pictureOfMaze
--main = drawingOf (pictureOfMaze (C (-1) 2))
