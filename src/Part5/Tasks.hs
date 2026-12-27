module Part5.Tasks where

-- import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ acc [] = acc
myFoldl f acc (x:xs) = myFoldl f (f acc x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ acc [] = acc
myFoldr f acc (x:xs) = f x (myFoldr f acc xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr (\x xs -> f x : xs) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (\x xs -> f x ++ xs) []

myConcat :: [[a]] -> [a]
myConcat = myFoldr (++) []

myReverse :: [a] -> [a]
myReverse = myFoldl (\xs x -> x : xs) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr step []
  where
    step x xs = if p x then x : xs else xs

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr step ([], [])
  where
    step x pair
      | p x = (x : fst pair, snd pair)
      | otherwise = (fst pair, x : snd pair)

