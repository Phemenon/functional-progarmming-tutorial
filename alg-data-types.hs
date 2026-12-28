data Month = January | February | March | April | May | June | July | Augustt | September | October | November | December deriving (Show, Eq, Enum, Bounded)

daysInMonth :: Month -> Integer
daysInMonth February = 28
daysInMonth m
 | m `elem` [April, June, September, November] = 30
 | otherwise = 31

nextMonth :: Month -> Month
nextMonth December = January
nextMonth m        = succ m

nextDay :: Integer -> Month -> (Integer, Month)
nextDay d m
  | d + 1 > daysInMonth m = (1, nextMonth m)
  | otherwise             = (d + 1, m)
