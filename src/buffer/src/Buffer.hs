{-# Language TypeOperators , GADTs #-}
module Buffer where

data Buffer a = Buffer Int [a] deriving (Read,Show)

bufferLength :: Buffer a -> Int
bufferLength (Buffer a _) = a

buffer :: a -> Buffer a -> Buffer a
buffer x (Buffer i xs) = Buffer i (take i (x:xs))

que :: Buffer a -> a -> (Buffer a,Maybe a)
que (Buffer i xs) x = (Buffer i (take i (x:xs)),if length xs < i then Nothing else Just $ last xs)

fromBuffer :: Buffer a -> [a]
fromBuffer (Buffer i xs) = xs

emptyBuffer :: Int -> Buffer a 
emptyBuffer n = Buffer n []

clearBuffer :: Buffer a -> Buffer a
clearBuffer b = emptyBuffer (bufferLength b)

collapse :: b ~ Double => s -> (s -> a -> (s, b)) -> [a] -> b
collapse s sf [] = 0
collapse s sf [x] = snd $ sf s x
collapse s sf (x:xs) = collapse (fst $ sf s x) sf xs

collapseBuffer :: o ~ Double => (s,s -> a -> (s,o)) -> Buffer a -> o
collapseBuffer (s,sf) (Buffer i xs) = collapse s sf xs

deconstructBuffer :: Buffer a -> (a,[a])
deconstructBuffer (Buffer i (x:xs)) = (x,xs)

consumeBuffer :: o ~ Double => (a -> s) -> (s -> a -> (s,o)) -> Buffer a ->  o
consumeBuffer f fs buf = let (x,xs) = deconstructBuffer buf in collapse (f x) fs xs
