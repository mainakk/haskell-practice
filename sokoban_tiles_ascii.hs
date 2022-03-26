{-# LANGUAGE OverloadedStrings #-}
import CodeWorld
import Data.List

wall, ground, storage, box :: Picture
playerRightFaced, playerLeftFaced, playerUpFaced, playerDownFaced :: Picture
playerWithFace :: Double -> Double -> Picture
data Tile = Blank | Wall | Ground | Storage | Box deriving (Enum, Eq)
data Direction = R | U | L | D deriving (Enum, Eq)
drawTile :: Tile -> Picture
data Coord = C Int Int deriving (Show)
data State = S Coord Direction [Coord] Int deriving Eq
drawTileAt :: (Coord -> Tile) -> Coord -> Picture
noBoxMaze :: (Coord -> Tile) -> Coord -> Tile
mazeWithBoxes :: (Coord -> Tile) -> [Coord] -> Coord -> Tile
pictureOfMaze :: (Coord -> Tile) -> Picture
pictureOfPlayerFace :: Direction -> Picture
draw21times :: (Int -> Picture) -> Picture
data Maze = Maze Coord (Coord -> Tile)

isGraphClosed :: Eq a => a -> (a -> [a]) -> (a -> Bool) -> Bool
isGraphClosed initial adjacent isOk =
  go [] [initial]
  where
    go _ [] = True
    go seen (u:us)
      | u `elem` seen = go seen us
      | not (isOk u) = False
      | otherwise = go (u:seen) (adjacent u ++ us)

allDirections :: [Direction]
allDirections = [R, U, L, D]

isClosed :: Maze -> Bool
isClosed (Maze initial mazeFn)
  = mazeFn initial `elem` [Ground, Storage]
  && isGraphClosed initial adjacent isOk
  where
    adjacent :: Coord -> [Coord]
    isOk :: Coord -> Bool
    adjacent a = filter (\node -> mazeFn node /= Wall) (map (`adjacentCoords` a) allDirections)
    isOk a = mazeFn a /= Blank

instance Eq Coord where
  C x1 y1 == C x2 y2 = x1 == x2 && y1 == y2
  c1 /= c2 = not (c1 == c2)

wall = colored gray (solidRectangle 1 1)
ground = colored yellow (solidRectangle 1 1)
storage = colored black (solidCircle 0.4) & colored yellow (solidRectangle 1 1)
box = colored brown (solidRectangle 1 1)

playerWithFace upperLip lowerLip = colored blue (sector upperLip lowerLip 0.4) & colored yellow (solidRectangle 1 1)
playerRightFaced = playerWithFace (pi / 4) (pi * 7 / 4)
playerUpFaced    = playerWithFace (pi / 4) (-pi * 5 / 4)
playerLeftFaced  = playerWithFace (pi * 3 / 4) (-pi * 3 / 4)
playerDownFaced  = playerWithFace (pi * 5 / 4) (-pi / 4)

pictureOfPlayerFace R = playerRightFaced
pictureOfPlayerFace U = playerUpFaced
pictureOfPlayerFace L = playerLeftFaced
pictureOfPlayerFace D = playerDownFaced

drawTile Blank   = blank
drawTile Wall    = wall
drawTile Ground  = ground
drawTile Storage = storage
drawTile Box     = box

noBoxMaze maze c
  | maze c == Box = Ground
  | otherwise     = maze c

eqCoord (C x1 y1) (C x2 y2) = x1 == x2 && y1 == y2

mazeWithBoxes maze boxes c
  | c `elem` boxes = Box
  | otherwise        = noBoxMaze maze c

drawTileAt maze (C x y) = translated (fromIntegral x) (fromIntegral y) (drawTile (noBoxMaze maze (C x y)))

draw21times something = go (-10)
  where
    go 11 = blank
    go n = something n & go (n + 1)

pictureOfMaze maze = draw21times (\x -> draw21times (\y -> drawTileAt maze (C x y)))

initialPlayerPosition :: Int -> Coord
initialPlayerPosition n = initialPos
  where
    Maze initialPos _ = mazes !! n

collect21times something = go (-10)
  where
    go 11 = []
    go n = something n ++ go (n + 1)

initialBoxes :: Int -> [Coord]
initialBoxes n = collect21times (\x -> collect21times (\y -> case nthMaze n (C x y) of
  Box -> [C x y]
  _   -> []
  ))

initialState :: Int -> State
initialState n = S (initialPlayerPosition n) R (initialBoxes n) n

atCoord :: Coord -> Picture -> Picture
atCoord (C x y) = translated (fromIntegral x) (fromIntegral y)

adjacentCoords :: Direction -> Coord -> Coord
adjacentCoords R (C x y) = C (x + 1) y
adjacentCoords U (C x y) = C x (y + 1)
adjacentCoords L (C x y) = C (x - 1) y
adjacentCoords D (C x y) = C x (y - 1)

isMoveSuccessful :: State -> Bool
isMoveSuccessful (S c dir boxes level) = case mazeWithBoxes maze boxes newCoord of
  Box     -> case mazeWithBoxes maze boxes (adjacentCoords dir newCoord) of
    Storage -> True
    Ground  -> True
    _       -> False
  Storage -> True
  Ground  -> True
  _       -> False
  where
    maze  = nthMaze level
    newCoord = adjacentCoords dir c

moveFromTo :: Eq a => a -> a -> a -> a
moveFromTo a b c
  | a == c    = b
  | otherwise = c

moveBoxes :: Coord -> Coord -> [Coord] -> [Coord]
moveBoxes sourceCoord destCoord = map (moveFromTo sourceCoord destCoord)

restrictedState :: State -> State
restrictedState (S c dir boxes level)
  | isMoveSuccessful (S c dir boxes level) = S newCoord dir (moveBoxes newCoord (adjacentCoords dir newCoord) boxes) level
  | otherwise = S c dir boxes level
    where
      newCoord = adjacentCoords dir c

isOnStorage :: (Coord -> Tile) -> Coord -> Bool
isOnStorage maze c = maze c == Storage

isWon :: State -> Bool
isWon (S c dir boxes level) = all (isOnStorage (nthMaze level)) boxes

nthMaze :: Int -> (Coord -> Tile)
nthMaze n = maze
  where
    Maze _ maze = mazes !! n

handleEvent :: Event -> State -> State
handleEvent (KeyPress key) (S c dir boxes level)
  | key == " " && won && not isLastLevel = S (initialPlayerPosition nextLevel) R (initialBoxes nextLevel) nextLevel
  | won = S c dir boxes level
  | key == "Right" = restrictedState (S c R boxes level)
  | key == "Up"    = restrictedState (S c U boxes level)
  | key == "Left"  = restrictedState (S c L boxes level)
  | key == "Down"  = restrictedState (S c D boxes level)
  | otherwise      = S c dir boxes level
    where
      won = isWon (S c dir boxes level)
      isLastLevel = level == length mazes - 1
      nextLevel = level + 1
handleEvent _ s = s

winScreen :: Picture
winScreen = atCoord (C 0 6) (scaled 3 3 (lettering "You won!"))

allWinScreen :: Picture
allWinScreen = atCoord (C 0 6) (scaled 3 3 (lettering "All done!"))

handleDraw :: State -> Picture
handleDraw (S c dir boxes level) = (if isWon (S c dir boxes level) then (if isLastLevel then allWinScreen else winScreen) else blank)
  & atCoord c (pictureOfPlayerFace dir) & pictureOfBoxes boxes & pictureOfMaze (nthMaze level)
    where
      isLastLevel = level == length mazes - 1

startScreen :: Picture
startScreen = scaled 3 3 (lettering "Sokoban!")

data SSState world = StartScreen | Running world deriving Eq

data Activity world = Activity
  world
  (Event -> world -> world)
  (world -> Picture)

resettable :: Activity s -> Activity s
resettable (Activity state0 handle draw)
  = Activity state0 handle' draw
  where
    handle' (KeyPress key) _
      | key == "Esc" = state0
    handle' e s = handle e s

withStartScreen :: Activity s -> Activity (SSState s)
withStartScreen (Activity state0 handle draw)
  = Activity state0' handle' draw'
  where
    state0' = StartScreen
    handle' (KeyPress key) StartScreen
      | key == " " = Running state0
    handle' _ StartScreen = StartScreen
    handle' e (Running s) = Running (handle e s)
    draw' StartScreen = startScreen
    draw' (Running s) = draw s

data WithUndo a = WithUndo a [a]

withUndo :: Eq s => Activity s -> Activity (WithUndo s)
withUndo (Activity state0 handle draw)
  = Activity state0' handle' draw'
  where
    state0' = WithUndo state0 []
    handle' (KeyPress key) (WithUndo s stack)
      | key == "U" = case stack of s':stack' -> WithUndo s' stack'
                                   []        -> WithUndo s []
    handle' e              (WithUndo s stack)
      | s' == s   = WithUndo s stack
      | otherwise = WithUndo s' (s:stack)
        where s' = handle e s
    draw' (WithUndo s _) = draw s

runActivity :: Activity s -> IO ()
runActivity (Activity state0 handle draw)
  = activityOf state0 handle draw

pictureOfBoxes :: [Coord] -> Picture
pictureOfBoxes cs = foldl (&) blank (map (\c -> atCoord c (drawTile Box)) cs)

sokoban :: Activity State
sokoban = Activity (initialState 0) handleEvent handleDraw

main :: IO ()
main = runActivity (resettable (withUndo (withStartScreen sokoban)))

mazes :: [Maze]
mazes = [
  (Maze (C 1 1)       maze9),
  (Maze (C 0 0)       maze8),
  (Maze (C (-3) 3)    maze7),
  (Maze (C (-2) 4)    maze6),
  (Maze (C 0 1)       maze5),
  (Maze (C 1 (-3))    maze4),
  (Maze (C (-4) 3)    maze3),
  (Maze (C 0 1)       maze1)]

maze1 :: Coord -> Tile
maze1 (C x y)
  | abs x > 4  || abs y > 4  = Blank
  | abs x == 4 || abs y == 4 = Wall
  | x ==  2 && y <= 0        = Wall
  | x ==  3 && y <= 0        = Storage
  | x >= -2 && y == 0        = Box
  | otherwise                = Ground

maze3 :: Coord -> Tile
maze3 (C (-5) (-5)) = Wall
maze3 (C (-5) (-4)) = Wall
maze3 (C (-5) (-3)) = Wall
maze3 (C (-5) (-2)) = Wall
maze3 (C (-5) (-1)) = Wall
maze3 (C (-5)   0 ) = Wall
maze3 (C (-5)   1 ) = Wall
maze3 (C (-5)   2 ) = Wall
maze3 (C (-5)   3 ) = Wall
maze3 (C (-5)   4 ) = Wall

maze3 (C (-4) (-5)) = Wall
maze3 (C (-4) (-4)) = Ground
maze3 (C (-4) (-3)) = Ground
maze3 (C (-4) (-2)) = Ground
maze3 (C (-4) (-1)) = Ground
maze3 (C (-4)   0 ) = Ground
maze3 (C (-4)   1 ) = Ground
maze3 (C (-4)   2 ) = Ground
maze3 (C (-4)   3 ) = Ground
maze3 (C (-4)   4 ) = Wall

maze3 (C (-3) (-5)) = Wall
maze3 (C (-3) (-4)) = Ground
maze3 (C (-3) (-3)) = Wall
maze3 (C (-3) (-2)) = Wall
maze3 (C (-3) (-1)) = Wall
maze3 (C (-3)   0 ) = Wall
maze3 (C (-3)   1 ) = Ground
maze3 (C (-3)   2 ) = Wall
maze3 (C (-3)   3 ) = Ground
maze3 (C (-3)   4 ) = Wall
maze3 (C (-3)   5 ) = Wall

maze3 (C (-2) (-5)) = Wall
maze3 (C (-2) (-4)) = Box
maze3 (C (-2) (-3)) = Ground
maze3 (C (-2) (-2)) = Ground
maze3 (C (-2) (-1)) = Ground
maze3 (C (-2)   0 ) = Wall
maze3 (C (-2)   1 ) = Ground
maze3 (C (-2)   2 ) = Box
maze3 (C (-2)   3 ) = Box
maze3 (C (-2)   4 ) = Ground
maze3 (C (-2)   5 ) = Wall

maze3 (C (-1) (-6)) = Wall
maze3 (C (-1) (-5)) = Wall
maze3 (C (-1) (-4)) = Ground
maze3 (C (-1) (-3)) = Ground
maze3 (C (-1) (-2)) = Ground
maze3 (C (-1) (-1)) = Ground
maze3 (C (-1)   0 ) = Wall
maze3 (C (-1)   1 ) = Ground
maze3 (C (-1)   2 ) = Ground
maze3 (C (-1)   3 ) = Box
maze3 (C (-1)   4 ) = Ground
maze3 (C (-1)   5 ) = Wall
maze3 (C (-1)   6 ) = Wall

maze3 (C   0  (-6)) = Wall
maze3 (C   0  (-5)) = Ground
maze3 (C   0  (-4)) = Ground
maze3 (C   0  (-3)) = Ground
maze3 (C   0  (-2)) = Ground
maze3 (C   0  (-1)) = Ground
maze3 (C   0    0 ) = Wall
maze3 (C   0    1 ) = Wall
maze3 (C   0    2 ) = Wall
maze3 (C   0    3 ) = Wall
maze3 (C   0    4 ) = Ground
maze3 (C   0    5 ) = Ground
maze3 (C   0    6 ) = Wall

maze3 (C   1  (-6)) = Wall
maze3 (C   1  (-5)) = Ground
maze3 (C   1  (-4)) = Ground
maze3 (C   1  (-3)) = Ground
maze3 (C   1  (-2)) = Ground
maze3 (C   1  (-1)) = Ground
maze3 (C   1    0 ) = Wall
maze3 (C   1    1 ) = Storage
maze3 (C   1    2 ) = Storage
maze3 (C   1    3 ) = Storage
maze3 (C   1    4 ) = Ground
maze3 (C   1    5 ) = Ground
maze3 (C   1    6 ) = Wall

maze3 (C   2  (-6)) = Wall
maze3 (C   2  (-5)) = Wall
maze3 (C   2  (-4)) = Ground
maze3 (C   2  (-3)) = Ground
maze3 (C   2  (-2)) = Ground
maze3 (C   2  (-1)) = Ground
maze3 (C   2    0 ) = Wall
maze3 (C   2    1 ) = Wall
maze3 (C   2    2 ) = Wall
maze3 (C   2    3 ) = Wall
maze3 (C   2    4 ) = Wall
maze3 (C   2    5 ) = Wall
maze3 (C   2    6 ) = Wall

maze3 (C   3  (-5)) = Wall
maze3 (C   3  (-4)) = Ground
maze3 (C   3  (-3)) = Ground
maze3 (C   3  (-2)) = Storage
maze3 (C   3  (-1)) = Ground
maze3 (C   3    0 ) = Wall

maze3 (C   4  (-5)) = Wall
maze3 (C   4  (-4)) = Wall
maze3 (C   4  (-3)) = Wall
maze3 (C   4  (-2)) = Wall
maze3 (C   4  (-1)) = Wall
maze3 (C   4    0 ) = Wall

maze3 _ = Blank

maze4 :: Coord -> Tile
maze4 (C x y)
  | abs x > 4  || abs y > 4      = Blank
  | abs x == 4 || abs y == 4     = Wall
  | x ==  2 && y <   0           = Wall
  | x >= -1 && y ==  1 && x <= 2 = Wall
  | x == -3 && y ==  1           = Wall
  | x ==  0 && y ==  3           = Wall
  | x ==  0 && y ==  0           = Wall
  | x ==  3 && y == -3           = Storage
  | x ==  1 && y ==  2           = Storage
  | x == -3 && y ==  2           = Storage
  | x ==  1 && y == -1           = Storage
  | x == -2 && y ==  1           = Box
  | x ==  2 && y ==  2           = Box
  | x <=  1 && y == -2 && x >= 0 = Box
  | otherwise                    = Ground

maze5 :: Coord -> Tile
maze5 (C x y)
  | abs x >  4 || abs y >  4           = Blank
  | abs x == 4 || abs y == 4           = Wall
  | x ==     1 && y <      0           = Wall
  | x ==    -3 && y ==    -2           = Wall
  | x <=     1 && x >     -2 && y == 0 = Wall
  | x >     -3 && x <      3 && y == 2 = Wall
  | x ==     3 && y >      1           = Storage
  | y ==    -2 && x <      0           = Box
  | y ==    -2 && x ==     2           = Box
  | y ==    0  && x ==     3           = Box
  | y == -1    && x > 1      && x < 4  = Storage
  | otherwise                          = Ground

maze6 :: Coord -> Tile
maze6 (C x y)
  | abs x > 3  || abs y > 5                 = Blank
  | abs x == 3 || (abs y == 5 && abs x < 4) = Wall
  | x == 0 && abs y < 4                     = Storage
  | x == -1 && (y == 0 || abs y == 2)       = Box
  | x == 1 && (abs y == 1 || abs y == 3)    = Box
  | x == (-2) &&  y == 1                    = Wall
  | otherwise                               = Ground

maze7 :: Coord -> Tile
maze7 (C x y)
  | abs x > 4  || abs y > 4   = Blank
  | abs x == 4 || abs y == 4  = Wall
  | not (x == 2)  && y == 2   = Wall
  | not (x == -2)  && y == -1 = Wall
  | x ==  3 && y == -3        = Storage
  | x == 2 && y == 2          = Box
  | otherwise                 = Ground

maze8 :: Coord -> Tile
maze8 (C x y)
  | abs x > 10 || abs y > 10    = Blank
  | x == 0 && y == 0            = Ground
  | abs x == 9 && abs y == 9    = Wall
  | abs x == 10 || abs y == 10  = Wall
  | x == y                      = Storage
  | abs x == abs y              = Box
  | x < 0 && x > (-9) && y == 0 = Box
  | x > 0 && x < 9 && y == 0    = Storage
  | otherwise                   = Ground

maze9 :: Coord -> Tile
maze9 (C x y)
  | abs x > 4  || abs y > 4                  = Blank
  | abs x == 4 || abs y == 4 || x == -3      = Wall
  | x == -2 && (y == 3 || y == 0)            = Wall
  | x == -1 &&  y == -1                      = Wall
  | x == -0 &&  y == 1                       = Wall
  | x ==  3 &&  y == 0                       = Wall
  | x <   0 && (y == 2 || y == -3)           = Storage
  | x == -1 &&  y == 1                       = Storage
  | x ==  0 && (y == 2 || y == 0 || y == -1) = Box
  | x ==  1 &&  y == -2                      = Box
  | x ==  2 &&  y == -3                      = Box
  | otherwise                                = Ground

maze4'' :: Coord -> Tile
maze4'' (C 1 (-3)) = Box
maze4'' c = maze4 c

maze4' :: Coord -> Tile
maze4' (C 0 1) = Blank
maze4' c = maze4 c

maze9' :: Coord -> Tile
maze9' (C 3 0) = Box
maze9' (C 4 0) = Box
maze9'  c      = maze9 c