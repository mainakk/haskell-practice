fib :: Integer -> Integer

fib 0 = 1
fib 1 = 1
fib n = fib (n -1) + fib (n -2)

fibs1 :: [Integer]

fibs1 = map fib [0..]

fibs2 :: [Integer]

fibs2 = 1 : 1 : zipWith (+) fibs2 (tail fibs2)

data Stream a = Cons a (Stream a)

streamToList :: Stream a -> [a]

streamToList (Cons x xs) = x : streamToList xs

instance Show a => Show (Stream a) where
    show stream = show (take 20 (streamToList stream))

streamRepeat :: a -> Stream a

streamRepeat a = Cons a (streamRepeat a)

streamMap :: (a -> b) -> Stream a -> Stream b

streamMap f (Cons x xs) = Cons (f x) (streamMap f xs)

streamIterate :: (a -> a) -> a -> Stream a

streamIterate f seed = Cons seed (streamIterate f (f seed))

streamInterleave :: Stream a -> Stream a -> Stream a

streamInterleave (Cons a as) bs = Cons a (streamInterleave bs as)

nats :: Stream Integer

nats = Cons 0 (streamMap succ nats)

ruler :: Stream Integer

ruler = streamInterleave (streamRepeat 0) (streamMap succ ruler)
