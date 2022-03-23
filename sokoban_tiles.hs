{-# LANGUAGE OverloadedStrings #-}
import CodeWorld

wall, ground, storage, box :: Picture
playerRightFaced, playerLeftFaced, playerUpFaced, playerDownFaced :: Picture
playerWithFace :: Double -> Double -> Picture
data Tile = Blank | Wall | Ground | Storage | Box deriving (Enum, Eq)
data Direction = R | U | L | D deriving (Enum, Eq)
drawTile :: Tile -> Picture
data Coord = C Integer Integer deriving (Show)
data State = S Coord Direction (List Coord) Integer deriving Eq
drawTileAt :: (Coord -> Tile) -> Coord -> Picture
noBoxMaze :: (Coord -> Tile) -> Coord -> Tile
mazeWithBoxes :: (Coord -> Tile) -> List Coord -> Coord -> Tile
pictureOfMaze :: (Coord -> Tile) -> Picture
pictureOfPlayerFace :: Direction -> Picture
draw21times :: (Integer -> Picture) -> Picture
data Maze = Maze Coord (Coord -> Tile) 
data List a = Empty | Entry a (List a) deriving (Show, Eq)

elemList :: Eq a => a -> List a -> Bool
elemList ain Empty = False
elemList ain (Entry a as) = ain == a || elemList ain as

appendList :: List a -> List a -> List a
appendList Empty Empty                  = Empty
appendList a     Empty                  = a
appendList Empty b                      = b
appendList (Entry a as) (Entry b Empty) = Entry a (appendList as (Entry b Empty))
appendList a (Entry b bs)               = appendList (appendList a (Entry b Empty)) bs

listLength :: List a -> Integer
listLength Empty = 0
listLength (Entry a as) = 1 + listLength as

mapList :: (a -> b) -> List a -> List b
mapList _ Empty = Empty
mapList f (Entry c cs) = Entry (f c) (mapList f cs)

filterList :: (a -> Bool) -> List a -> List a
filterList _ Empty = Empty
filterList fn (Entry a as)
  | fn a      = Entry a (filterList fn as)
  | otherwise = filterList fn as

nth :: List a -> Integer -> a
nth Empty _ = error "list too short"
nth (Entry a as) 1 = a
nth (Entry a as) n = nth as (n - 1)

isGraphClosed :: Eq a => a -> (a -> List a) -> (a -> Bool) -> Bool
isGraphClosed initial adjacent isOk =
  go Empty (Entry initial Empty)
  where
    go _ Empty = True
    go seen (Entry u us)
      | elemList u seen = go seen us
      | not (isOk u) = False
      | otherwise = go (Entry u seen) (appendList (adjacent u) us)

allDirections :: List Direction
allDirections = Entry R (Entry U (Entry L (Entry D Empty)))

isClosed :: Maze -> Bool
isClosed (Maze initial mazeFn)
  = elemList (mazeFn initial) (Entry Ground (Entry Storage Empty))
  && isGraphClosed initial adjacent isOk
  where
    adjacent :: Coord -> List Coord
    isOk :: Coord -> Bool
    adjacent a = filterList (\node -> mazeFn node /= Wall) (mapList (\dir -> adjacentCoords dir a) allDirections)
    isOk a = mazeFn a /= Blank

pictureOfBools :: List Bool -> Picture
pictureOfBools xs = translated (-fromIntegral k /2) (fromIntegral k) (go 0 xs)
  where n = listLength xs
        k = findK 0 -- k is the integer square of n
        findK i | i * i >= n = i
                | otherwise  = findK (i+1)
        go _ Empty = blank
        go i (Entry b bs) =
          translated (fromIntegral (i `mod` k))
                     (-fromIntegral (i `div` k))
                     (pictureOfBool b)
          & go (i+1) bs

        pictureOfBool True =  colored green (solidCircle 0.4)
        pictureOfBool False = colored red   (solidCircle 0.4)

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
  | elemList c boxes = Box
  | otherwise        = noBoxMaze maze c

drawTileAt maze (C x y) = translated (fromIntegral x) (fromIntegral y) (drawTile (noBoxMaze maze (C x y)))

draw21times something = go (-10)
  where
    go 11 = blank
    go n = something n & go (n + 1)

pictureOfMaze maze = draw21times (\x -> draw21times (\y -> drawTileAt maze (C x y)))

initialPlayerPosition :: Integer -> Coord
initialPlayerPosition n = initialPos
  where
    Maze initialPos _ = nth mazes n

collect21times something = go (-10)
  where
    go 11 = Empty
    go n = appendList (something n) (go (n + 1))

initialBoxes :: Integer -> List Coord
initialBoxes n = collect21times (\x -> collect21times (\y -> case nthMaze n (C x y) of
  Box -> Entry (C x y) Empty
  _   -> Empty
  ))

initialState :: Integer -> State
initialState n = S (initialPlayerPosition n) R (initialBoxes n) n

atCoord :: Coord -> Picture -> Picture
atCoord (C x y) pic = translated (fromIntegral x) (fromIntegral y) pic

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

moveBoxes :: Coord -> Coord -> List Coord -> List Coord
moveBoxes sourceCoord destCoord boxes = mapList (moveFromTo sourceCoord destCoord) boxes

restrictedState :: State -> State
restrictedState (S c dir boxes level)
  | isMoveSuccessful (S c dir boxes level) = S newCoord dir (moveBoxes newCoord (adjacentCoords dir newCoord) boxes) level
  | otherwise = S c dir boxes level
    where
      newCoord = adjacentCoords dir c

isOnStorage :: (Coord -> Tile) -> Coord -> Bool
isOnStorage maze c = maze c == Storage

allList :: List Bool -> Bool
allList Empty = True
allList (Entry a as) = a && allList as

isWon :: State -> Bool
isWon (S c dir boxes level) = allList (mapList (isOnStorage (nthMaze level)) boxes)

nthMaze :: Integer -> (Coord -> Tile)
nthMaze n = maze
  where
    Maze _ maze = nth mazes n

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
      isLastLevel = level == listLength mazes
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
      isLastLevel = level == listLength mazes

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

data WithUndo a = WithUndo a (List a)

withUndo :: Eq s => Activity s -> Activity (WithUndo s)
withUndo (Activity state0 handle draw)
  = Activity state0' handle' draw'
  where
    state0' = WithUndo state0 Empty
    handle' (KeyPress key) (WithUndo s stack)
      | key == "U" = case stack of Entry s' stack' -> WithUndo s' stack'
                                   Empty           -> WithUndo s Empty
    handle' e              (WithUndo s stack)
      | s' == s   = WithUndo s stack
      | otherwise = WithUndo s' (Entry s stack)
        where s' = handle e s
    draw' (WithUndo s _) = draw s

runActivity :: Activity s -> IO ()
runActivity (Activity state0 handle draw)
  = activityOf state0 handle draw

someBoxCoords :: List Coord
someBoxCoords = Entry (C 2 2) (Entry (C 3 3) (Entry (C (-1) 0) Empty))

combine :: List Picture -> Picture
combine Empty = blank
combine (Entry p ps) = p & combine ps

pictureOfBoxes :: List Coord -> Picture
pictureOfBoxes cs = combine (mapList (\c -> atCoord c (drawTile Box)) cs)

movingBoxes :: Activity (List Coord)
movingBoxes = Activity someBoxCoords handle draw
  where
    draw = pictureOfBoxes
    handle (KeyPress key) s
      | key == "Right" = mapList (adjacentCoords R) s
      | key == "Up" = mapList (adjacentCoords U) s
      | key == "Left" = mapList (adjacentCoords L) s
      | key == "Down" = mapList (adjacentCoords D) s
    handle _ s = s

sokoban :: Activity State
sokoban = Activity (initialState 1) handleEvent handleDraw

main :: IO ()
--main = runActivity movingBoxes
--main = drawingOf (pictureOfBoxes initialBoxes)
main = runActivity (resettable (withUndo (withStartScreen sokoban)))
--main = startScreenActivityOf initialState handleEvent pictureOfMaze
--main = drawingOf (pictureOfBools (mapList isClosed extraMazes))

intList1 :: List Integer
intList2 :: List Integer
intList1 = Entry 1 (Entry 2 (Entry 3 Empty))
intList2 = Entry 4 (Entry 5 (Entry 6 Empty))
--main = print (appendList intList1 intList2)

mazes :: List Maze
mazes =
  Entry (Maze (C 1 1)       maze9) $
  Entry (Maze (C 0 0)       maze8) $
  Entry (Maze (C (-3) 3)    maze7) $
  Entry (Maze (C (-2) 4)    maze6) $
  Entry (Maze (C 0 1)       maze5) $
  Entry (Maze (C 1 (-3))    maze4) $
  Entry (Maze (C (-4) 3)    maze3) $
  Entry (Maze (C 0 1)       maze1) $
  Empty
  
extraMazes :: List Maze
extraMazes =
  Entry (Maze (C 1 (-3))    maze4') $
  Entry (Maze (C 1 (-3))    maze4'') $
  Entry (Maze (C 1 1)       maze9') $
  mazes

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