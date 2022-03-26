import Prelude hiding (mapM)

--main = putStrLn "Hello World. Please enter a number:" >> getLine >>= \n -> case readMaybe n of
--                                                                             Just x  -> let m = x + 1 in putStrLn (show m)
--                                                                             Nothing -> putStrLn "That's not a number! Try again"

main = putStrLn "Hello World. Please enter a number:" >>
    readLn >>= \n ->
    let m = read n + 1 in
    putStrLn (show m)

main' :: IO()
main' = do putStrLn "Hello World. Please enter a number:"
           n <- readLn
           let m = n + 1
           putStrLn (show m)


data Tree a = Node (Tree a) a (Tree a) | Empty deriving (Show)

bindMaybe :: Maybe a -> (a -> Maybe b) -> Maybe b
bindMaybe mx f = case mx of
                   Nothing -> Nothing
                   Just x -> f x

zipTree :: (a -> b -> c) -> Tree a -> Tree b -> Maybe (Tree c)

zipTree _ Empty Empty = Just Empty
zipTree _ (Node _ _ _) Empty = Nothing
zipTree _ Empty (Node _ _ _) = Nothing
zipTree f (Node l1 x r1) (Node l2 y r2) =
    do l <- zipTree f l1 l2
       r <- zipTree f r1 r2
       return (Node l (f x y) r)

ordPairs :: Ord a => [a] -> [(a,a)]

ordPairs xs =
    xs >>= \x1 -> xs >>= \x2 -> if x1 < x2 then [(x1,x2)] else []

pairM :: Monad m => (a -> m b) -> (a, a) -> m (b, b)
pairM f (a1, a2) = f a1 >>= \b1 -> f a2 >>= \b2 -> return (b1, b2)

mapM :: Monad m => (a -> m b) -> [a] -> m [b]
mapM f [] = return []
mapM f (a:as) = f a >>= \b -> mapM f as >>= \bs -> return (b:bs)

filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM f [] = return []
filterM f (a:as) = f a >>= \b -> filterM f as >>= \bs -> return (if b then a:bs else bs)

zipWithM :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f [] [] = return []
zipWithM f _ [] = return []
zipWithM f [] _ = return []
zipWithM f (a:as) (b:bs) = f a b >>= \c -> zipWithM f as bs >>= \cs -> return (c:cs)
