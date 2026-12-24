-- consider partition function:
partition p [] = ([], [])
partition p (x:xs)
  | p x       = (x:l, r)
  | otherwise = (l, x:r)
  where (l, r) = partition p xs

-- what's the type of partition?
    -- ans partition :: (a -> Bool) -> [a] -> ([a], [a])

-- what does partition do?
    -- ans รับ function p ที่ return Bool และ list a เข้ามา โดยที่จะ return เป็นคู่อันดับที่เป็น list ทั้ง 2 ตัว สมาชิกใน list มาจากการเอาสมาชิกของ a ที่ทำให้ p return true มาไว้ใน list ตัวแรก ส่วน false เอาไว้ใน list ตัวที่ 2 โดยที่จะ เรียงตัวแรกก่อนจากนั้นจะ recursive tail ที่เหลือ

-- rewrite filter using partition 
    -- hint: see fst and snd functions
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p [] = []
myFilter p x = fst $ partition p x

-- rewrite quicksort without using list comprehension
    -- hint: modify the version with where
    -- hint: use partition
qsort []      = []
qsort (hd:tl) =
    qsort l ++ [hd] ++ qsort r
  where (l, r) = partition (< hd) tl

-- look up type Ordering
-- what is it for?
    -- ans ใช้กับ function ที่มีการเปรียบเทียบตัวแปร บ่งบอกว่า variable ที่มี type นี้สามารถนำมาเปรียบเทียบกันได้

-- how many constructors are there?
    -- ans 3 แบบ ได้แก่ LT | EQ | GT

-- how many ways can we pattern-match an Ordering value?
    -- ans 3 แบบ เพราะมี constructors 3 ตัว

-- write function gpa that computes grade-point average from a given list of letter grades
-- what's the type of gpa?
    -- ans gpa :: [String] -> Double
-- assume that possible grades are A, B+, B, C+, C, D+, D, F, W (W grades don't count)
-- assume (for now) that every course has the same credits
-- be sure to write small but reusable units of code
gradePoint :: [Char] -> Double
gradePoint g
 | g == "A" = 4.0
 | g == "Bp" = 3.5
 | g == "B" = 3.0
 | g == "Cp" = 2.5
 | g == "C" = 2.0
 | g == "Dp" = 1.5
 | g == "D" = 1.0
 | g == "F" = 0.0
 | otherwise = error "out of scope"

count :: [a] -> Double
count [] = 0.0
count (_:xs) = 1.0 + count xs

gpa :: [String] -> Double
gpa gs
    | gs == []  = 0.0
    | otherwise = sum pts / count pts
    where
        pts = map gradePoint gs