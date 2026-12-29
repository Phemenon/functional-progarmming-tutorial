-- write function elem that determines whether a given element is a member of a list
elem' :: Eq a => a -> [a] -> Bool
elem' _ [] = False
elem' m (x:xs)
  | m == x    = True
  | otherwise = elem' m xs

--   can you use fold?
elemFold :: Eq a => a -> [a] -> Bool
elemFold m l = foldr (\x acc -> x == m || acc) False l

-- rewrite partition using fold
    -- you might need to write another function
    -- be sure to think about efficiency by choosing the appropriate kind of fold
partition' :: [a] -> ([a], [a]) 
