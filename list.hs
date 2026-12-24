-- list.hs <-- this line is a comment 
-- type ghci to execute

-- len
len :: Integral t => [a] -> t
len [] = 0
len (x:xs) = 1 + len xs

-- join
join :: ([a], [a]) -> [a]
join ([], tl) = tl
join (x:xs, tl) = x : join (xs, tl)

-- zipper 
zipper :: ([a], [b]) -> [(a, b)]
zipper ([], ys) = []
zipper (xs, []) = []
zipper (x:xs, y:ys) = (x, y) : zipper (xs, ys)
-- in class
-- zipper :: ([a], [b]) -> [(a, b)]
-- zipper ([], _) = []
-- zipper (_, []) = []
-- zipper (x:xs, y:ys) = (x, y) : zipper (xs, ys)

-- rev
-- reference https://hackage.haskell.org/package/base-4.4.0.0/docs/Prelude.html#v:last
rev :: [a] -> [a]
rev [] = []
rev x = mylast x : rev(myinit x) 
-- inclass
-- rev :: [a] -> [a]
-- rev [] = []
-- rev (x:xs) = join (rev xs, [x]) or rev (x:xs) = rev xs ++ [x]

-- mylast
mylast :: [a] -> a
mylast [] = error "not thing in list"
mylast [x] = x
mylast (_:xs) = mylast xs

-- myinit
myinit :: [a] -> [a]
myinit [] = []
myinit [x] = []
myinit (x:xs) = x : myinit xs

-- zipper'
zipper' :: [a] -> [b] -> [(a, b)]
zipper' [] _ = []
zipper' _ [] = []
zipper' (x:xs) (y:ys) = (x, y) : zipper' xs ys
-- type of zipper' [] is [b] -> [(a, b)] 

-- fac
fac :: Integral t => t -> t
fac 0 = 1
fac n = n * fac (n-1)
-- not safe because I didn't define fac n if n < 0 what will happened

-- recall your implementation of list reverse:
-- rev [] = []
-- rev (x:xs) = join (rev xs, [x])
-- how long does join take?
    -- Ans big-O of join is O(n), where n is a lenght of the first list in input
-- how long does your rev take to compute the reverse of a list
    -- Ans big-O is about O(n^2), where n is a lenght of the input list because ถ้า list ยาว n ตัว(เมื่อ n > 0) rev จะเรียก join n ครั้ง และเรียก recursive ตัวเองอีก (n-1) ครั้ง จะได้รวมๆ n * (n-1) = n^2 + n ครั้ง
-- are you satisfied with the running time?
    -- ไม่เพราะ big-O เป็น Polynomial ทำให้ growth rate สูง. ถ้าเราสามาถระบุ tail ของ list ได้โดยที่ไม่ต้องไล่ recursive ใน join เราจะสามารถทำให้ big-O ของ join เป็น O(1) ได้ ทำให้ big-O ของ rev = O(n)

-- Fibonacci numbers
fib :: Integral t => t -> t
fib n
    | n == 0    = 0
    | n == 1    = 1
    | n > 1     = fib (n-1) + fib (n-2)
    | otherwise = error "negative number"

-- how long does your fib take to compute fib n?
    -- Ans ประมาณ O(2^n) เพราะมีการเรียก recursive 2 รอบ คือ n-1 และ n-2 ทำให้จากตัวแรกแตกออกมา 2 กิ่ง แต่ละกิ่งแต่ได้กิ่งละ 2 เป็น Tree structure ที่มีความสูงเป็น 2^n
-- are you satisfied with the running time?
    -- Ans ไม่เพราะ big-O เป็น Exponential(แย่กว่า Polynomial). ถ้าเราสามารถให้สูตรแทนการ recursive ได้โดยที่ใช่แค่ค่า n ได้ big-O จะเป็น O(1)

list_map :: (a -> b) -> [a] -> [b]
list_map f l = aux f l []
    where 
        aux f [] res = reverse res
        aux f (x:xs) res = aux f xs (f x:res)
-- write three more test cases for list_map
    -- list_map (*2) (list_map (+2) [1, 2, 3]) expected [6, 8, 10]
    -- list_map reverse ["cat", "dog", "goat"] expected ["tac","god","taog"]
    -- list_map fib [3, 5, 7] expected [2,5,13]