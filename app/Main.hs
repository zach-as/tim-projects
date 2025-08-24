module Main where

import Data.Char

main :: IO ()
main = putStrLn "Hello, Haskell!"

absolute :: Int -> Int
absolute x
  | x < 0 = -x
  | otherwise = x

testCalc :: Int -> Int -> Int -> Int -> Bool
testCalc a b c d
  | ab > cd = True
  | otherwise = False
    where
    ab = a + b
    cd = c + d

sumList :: [Int] -> Int
sumList [] = 0
sumList (n:ns) = n + sumList ns

multList :: Num a => [a] -> a
multList [] = 1
multList (x:xs) = x * (multList xs)

lastElem :: [a] -> a
lastElem (a:as)
  | length as > 0 = lastElem as
  | otherwise = a

initOne :: [a] -> [a]
initOne [] = []
initOne (a:as)
  | length as > 0 = a:(initOne as)
  | otherwise = []

initTwo :: [a] -> [a]
initTwo as
  | length as > 1 = (take 1 as) ++ initTwo (drop 1 as)
  | otherwise = []

testStr :: String -> String
testStr "test" = "winner"
testStr s = s

halve :: [a] -> ([a],[a])
halve xs =(h1,h2)
  where
    hlen = (div) (length xs) 2
    h1 = take hlen xs
    h2 = drop hlen xs

third1 :: [a] -> a
third1 xs = head (drop 2 xs)

third2 :: [a] -> a
third2 xs = xs!!2

third3 :: [a] -> a
third3 (_:(_:(x:(_)))) = x

safetail1 :: [a] -> [a]
safetail1 xs = if null xs then [] else tail xs

safetail2 :: [a] -> [a]
safetail2 xs
  | null xs = []
  | otherwise = tail xs

safetail3 :: [a] -> [a]
safetail3 [] = []
safetail3 xs = tail xs

or1 :: Bool -> Bool -> Bool
or1 True _ = True
or1 _ True = True
or1 _ _ = False

condAnd :: Bool -> Bool -> Bool
condAnd a b = if a then b else False

mult3 :: Num a => a -> (a -> (a -> a))
mult3 = (\x -> (\y -> (\z -> x*y*z)))

luhnDouble :: Int -> Int
luhnDouble x
  | x2 > 9 = x2 - 9
  | otherwise = x2
    where
      x2 = (*2) x

everyOther1 :: [a] -> [a]
everyOther1 [] = []
everyOther1 (_:xs) = take 1 xs ++ everyOther1 (drop 1 xs) 

everyOther2 :: [a] -> [a]
everyOther2 [] = []
everyOther2 (x:xs) = x:(everyOther2 (drop 1 xs))

luhn :: [Int] -> Bool
luhn xs
  | mod (s1 + s2) 2 == 0 = True
  | otherwise = False
    where
      r = reverse xs
      s1 = sum (map luhnDouble (everyOther1 r)) 
      s2 = sum (everyOther2 r)

let2int :: Char -> Int
let2int c
  | isUpper c = ord c - ord 'A' 
  | otherwise = ord c - ord 'a' 

int2let :: Int -> Bool -> Char
int2let i u
  | u = chr (ord 'A' + mod i 26)
  | otherwise = chr (ord 'a' + mod i 26)

isAlphaNumeric :: Char -> Bool
isAlphaNumeric c = isLower c || isUpper c

shift :: Int -> Char -> Char
shift i c
  | isAlphaNumeric c = int2let (let2int c + i) (isUpper c)
  | otherwise = c

encode :: [Char] -> Int -> [Char]
encode cs i = [c | c <- map (shift i) cs]

decode :: [Char] -> Int -> [Char]
decode cs i = encode cs (-i)

grid :: Int -> Int -> [(Int,Int)]
grid x y = [(x',y') | x' <- [0..x], y' <- [0..y]]

square :: Int -> [(Int, Int)]
square n = [g | g <- gs, fst g /= snd g]
  where gs = grid n n

repl :: Int -> a -> [a]
repl n x = [x | _ <- [1..n]]

pyths :: Int -> [(Int,Int,Int)]
pyths n = [(x,y,z) | x <- [1..n], y <- [1..n], z <- [1..n], (^2) x + ((^2) y) == (^2) z]

factors :: Int -> [Int]
factors n = [n' | n' <- [1..n], (mod) n n' == 0] 

perfects :: Int -> [Int]
perfects n = [n' | n' <- [1..n], sum (init (factors n')) == n']

find :: Eq a => a -> [(a,b)] -> [b]
find k t = [v | (k',v) <- t, k' == k]

positions :: Char -> [Char] -> [Int]
positions c cs = find c (zip cs [0..])

scalarproduct :: [Int] -> [Int] -> Int
scalarproduct xs ys = sum [x * y | (x,y) <- xys]
  where xys = zip xs ys

factorial :: Int -> Int
factorial 0 = 1
factorial n
  | n < 0 = factorial (-n)
  | otherwise = n * factorial (n-1)

sumdown :: Int -> Int
sumdown 0 = 0
sumdown n
  | n > 0 = n + sumdown (n-1)
  | otherwise = n + sumdown (n+1)

expo :: (Eq a, Num a) => a -> a -> a
expo _ 0 = 1
expo b 1 = b
expo b e = b * (expo b (e-1)) 

euclid :: Int -> Int -> Int 
euclid x y = lastElem [xf | xf <- xfs, yf <- yfs, xf == yf]
  where
    xfs = factors x
    yfs = factors y

rAnd :: [Bool] -> Bool
rAnd [b] = b

rConcat :: [[a]] -> [a]
rConcat [] = []
rConcat (x:xs) = x ++ rConcat xs

rReplicate :: Int -> a -> [a]
rReplicate 1 x = [x]
rReplicate n x = x : rReplicate (n-1) x

rSelectElem :: (Eq n, Num n) => n -> [a] -> a
rSelectElem 0 (x:_) = x
rSelectElem n (_:xs) = rSelectElem (n-1) xs 

rContains :: Eq a => a -> [a] -> Bool
rContains x [] = False
rContains x (y:ys) = if x == y then True else rContains x ys 
