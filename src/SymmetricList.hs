module SymmetricList() where

--内置list上的帮助函数
single::[a] -> Bool
single []     = False
single (x:xs) = null xs

--a 是generic的type constructor变量，除了具体的函数定义，haskell几乎都在做类型的运算
type SymList a = ([a],[a]) --tuple of two lists，这里()和[]都是type constructor

--空的SL
nilSL::SymList a
nilSL = ([],[])

--把SL转化为一个一般的list 
fromSL::SymList a -> [a]
fromSL (xs,ys)  = xs ++ reverse ys

--判断是否是空的SL
nullSL::SymList a -> Bool
nullSL (xs,ys) = null xs && null ys

--判断SL是否只有一个元素
singleSL::SymList a -> Bool
singleSL (xs,ys) =  
    if single xs 
    then null ys
    else null xs && single ys 

--返回SL的长度
lengthSL::SymList a -> Int
lengthSL (xs,ys) = (length xs) + (length ys)

--把一个一般的list转化为SL 
toSL [] = nilSL 
toSL (x:xs) = 
    let (vs,us) = splitAt (div (length  (x:xs) ) 2) (x:xs) in
    (vs, reverse us)

--逻辑上的 表尾插入
--如果前半个list是空的话，说明整个list要么没有元素，要么只有一个元素（在ys中）。
snocSL::a -> SymList a -> SymList a
snocSL x (xs,ys) = if null xs then (ys,[x]) else (xs,x:ys)

--逻辑上的 表尾元素
--如果后半个list是空的话，前半个list要么没有元素，要么只有一个元素
lastSL::SymList a -> a
lastSL (xs,ys) 
    | null ys   = if null xs then error "lastSL of empty list" else  head xs
    | otherwise = head ys

--
consSL::a -> SymList a -> SymList a
consSL x (xs,ys) = if null ys then ([x],xs) else (x:xs, ys)

--逻辑上的 表头插入
headSL::SymList a -> a
headSL (xs,ys)  
    | null xs   = if null ys then error "headSL of an empty list" else head ys
    | otherwise = head xs

--去除表尾元素，返回剩下的元素作为一个SL
initSL::SymList a -> SymList a
initSL (xs,ys)
    | null ys = if null xs then error "initSL of an empty list" else nilSL
    | single ys = ( vs, reverse us)
    | otherwise = (xs,tail ys)
    where (vs,us) = splitAt (div (length  xs) 2) xs

--去除表头元素，返回剩下的元素作为一个list
tailSL::SymList a -> SymList a
tailSL (xs,ys)
    | null xs   = if null ys then error "tailSL of empty list" else nilSL
    | single xs = (reverse vs,us)
    | otherwise = (tail xs,ys)
    where (us,vs) = splitAt (div (length  ys) 2) ys