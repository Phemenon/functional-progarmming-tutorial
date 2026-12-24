-- rewrite list reverse using left fold
lReverse :: [a] -> [a]
lReverse l = foldl (flip (:)) [] l

-- rewrite list reverse using right fold
rReverse :: [a] -> [a]
rReverse l = foldl (\acc x -> x : acc) [] l

-- which version is more efficient, and why?
    -- ans version ที่ใช้ left fold เพราะ left fold เป็น tale-recursion ทำให้ใช้ runtime น้อยกว่า version ที่ใช้ right fold

-- rewrite map using fold
myMap :: (a -> b) -> [a] -> [b]
myMap f = foldr (\x acc -> f x : acc) []

-- rewrite filter using fold
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = foldr (\x acc -> if p x then x : acc else acc) []