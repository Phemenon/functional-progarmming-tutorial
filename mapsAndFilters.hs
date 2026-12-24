rev :: [a] -> [a]
rev l = rev_aux l []
  where rev_aux []     res = res
        rev_aux (x:xs) res =
          rev_aux xs (x:res)


-- filter_concat
filter_concat :: ([a] -> Bool) -> [[a]] -> [a]
-- filter_concat f l = filter_aux l []
--     where   filter_aux [] res = res
--             filter_aux (x:xs) res    
--                 | f x = filter_aux xs (res ++ x)
--                 | otherwise = filter_aux xs res 
filter_concat f l = concat (filter f l)

-- take_while
take_while :: (a -> Bool) -> [a] -> [a]
take_while f l = take_aux l []
    where   take_aux []     res = res
            take_aux (x:xs) res
                | f x           = take_aux xs (res ++ [x])
                | otherwise     = res  
            
-- anonymous function
-- [a] -> Bool
-- (<3) . lenght
