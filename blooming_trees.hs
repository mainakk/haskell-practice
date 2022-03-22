import CodeWorld

bloom :: Double -> Picture
bloom r = colored yellow (solidCircle r)

tree :: Integer -> Double -> Picture
tree 0 r = blank
tree n r = polyline [(0,0),(0,1)] & translated 0 1 (
  rotated (pi/10) (tree (n-1) r) &
  rotated (- pi/10) (tree (n-1) r) &
  bloom (r * fromIntegral (fromEnum (n == 1))))

treeAnimation :: Double -> Picture
treeAnimation t
  | t < 10    = tree 8 (t / 10)
  | otherwise = tree 8 1.0

main :: IO ()
main = animationOf treeAnimation
