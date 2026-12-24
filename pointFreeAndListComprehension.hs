-- write this function in point-free style: contains1 = \x l -> any (x<) l
-- hint: any :: (a -> Bool) -> [a] -> Bool
-- \x l -> any (x<) l
-- \x l -> (any (x<)) l
-- \x   -> any (x<)
-- \x   -> any ((<) x)
-- \x   -> any.(<) x
-- any.(<)
-- ans contains1 = any.(<)

-- write this function in point-free style: contains2 = \l x -> any (x<) l
-- hint: use flip function
-- ans contains2  = flip (any.(<))

-- len_comp
len_comp :: Integral t => [a] -> t
len_comp xs = sum [1 | _ <- xs]

-- [(x,y) | x <- [2,3,5], y <- [1,2,4], even $ x+y]
concatMap (\x -> filter (even . uncurry (+)) $ map (flip (,) x) [2,3,5]) [1,2,4] 
