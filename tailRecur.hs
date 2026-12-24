-- Fibonacci numbers
fib :: Integral t => t -> t
fib n = fib_aux 0 0 1
  where
    fib_aux i res res'
      | i == n    = res
      | otherwise =
          fib_aux (i+1) res' (res+res')


-- list map
list_map :: (a -> b) -> [a] -> [b]
list_map f l = aux f l []
    where 
        aux f [] res = reverse res
        aux f (x:xs) res = aux f xs (f x:res)
-- write three more test cases for list_map
    -- list_map (*2) (list_map (+2) [1, 2, 3]) expected [6, 8, 10]
    -- list_map reverse ["cat", "dog", "goat"] expected ["tac","god","taog"]
    -- list_map fib [3, 5, 7] expected [2,5,13]

-- zipper
zipper :: [a] -> [b] -> [(a, b)]
zipper x y = aux x y []
    where 
        aux [] _ res = reverse res
        aux _ [] res = reverse res
        aux (x:xs) (y:ys) res = aux xs ys ((x, y):res)

-- the list of Fibonacci numbers
fibs :: Integral a => [a]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)
