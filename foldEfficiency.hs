-- write function elem that determines whether a given element is a member of a list
elem' :: Eq a => a -> [a] -> Bool
elem' _ [] = False
elem' m (x:xs)
  | m == x = True
  | otherwise = elem' m xs

--   can you use fold?
elemFold :: Eq a => a -> [a] -> Bool
elemFold m l = foldr (\x acc -> x == m || acc) False l

-- rewrite partition using fold
    -- you might need to write another function
    -- be sure to think about efficiency by choosing the appropriate kind of fold
collect :: (a -> Bool) -> a -> ([a], [a]) -> ([a], [a])
collect p x (y, n)
  | p x = (x : y, n)
  | otherwise = (y, x : n)

partition' :: (a -> Bool) -> [a] -> ([a], [a])
partition' f = foldr (collect f) ([], []) 

-- define foldl in terms of foldr
foldl' :: Foldable t => (b -> a -> b) -> b -> t a -> b
    -- (\x g -> (\acc -> g(f acc x))) ทำหน้าที่สร้าง function b->b ที่รอบรับ acc อยู่ ดังนั้น acc ของ foldl ต้องอยู่ตัวสุดท้าย id = initial value, xs = list
foldl' f col xs = foldr (\x g -> (\acc -> g(f acc x))) id xs col

-- can you do the other direction?
foldr' :: (a -> b -> b) -> b -> [a] -> b
foldr' f col xs = foldl (\g x -> (\acc -> g (f x acc))) id xs col

