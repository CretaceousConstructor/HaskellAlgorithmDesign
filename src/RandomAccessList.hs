module RandomAccessList(
    RAList,
    nilRA,
    nullRA,
    fetchRA,
    fromRA
) where
import Data.Type.Nat
import qualified  Data.Nat


--随机存取list的组成部分：二叉树。 Nat是自然数，表示一棵树的叶子节点数目
data Tree a = Leaf a | Node Nat (Tree a) (Tree a)

size :: Tree a -> Nat
size (Leaf x) = 1
size (Node n _ _) = n

--下面这个函数主要是为了维护Tree中的size大小,size定义为树的叶子节点的总数
node ::Tree a -> Tree a -> Tree a
node t1 t2 = Node (size t1 + size t2) t1 t2


--随机存取list的定义：
data Digit a = Zero | One (Tree a)  --比特位上挂载树的结构
type RAList a = [Digit a] --a list of Digit a

--从RAL转化成普通的list
--concatMap  接受一个函数和一个Foldable。然后把这个Foldable中的值一个一个从左到右传给函数，函数每次接受一个值，就用这个值产生一个list。最后把所有产生的list缝合在一起
--下面的定义中，一个RAList作为一个Foldable，比如：
{--
[   Zero,
    One (Node 2 (Leaf 'a') (Leaf 'b')),
    One (Node 4 (Node 2 (Leaf 'c') (Leaf 'd'))
                (Node 2 (Leaf 'e') (Leaf 'f')))] 
--}
fromRA::RAList a -> [a]
fromRA = concatMap from
         where  from Zero =[]
                from (One t) = fromT t

--从Tree结构转换成普通的list
fromT ::Tree a -> [a]
fromT (Leaf x) =[x]
fromT (Node _ t1 t2) = fromT t1 ++ fromT t2

--从左往右开始寻找元素，比如6个元素，倒顺序的6表示为 0 1 1，那么我们就从0开始往右边前进。思路和二分查找类似
fetchRA::Nat -> RAList a -> a

--index太大！
fetchRA k [] = error "index too large"
--越过Zero（Zero上面不挂元素的）
fetchRA k (Zero  : xs) = fetchRA k xs
--右边的的树根上挂了 size t个节点
fetchRA k (One t : xs) = if k < size t --找的元素就在这个树上
                         then fetchT k t 
                         else fetchRA (k - size t) xs

fetchT ::Nat -> Tree a -> a
fetchT 0 (Leaf x) = x
fetchT k (Node n t1 t2) = 
                        if k < m
                        then fetchT k t1 else fetchT (k - m) t2
                        where m = n `div` 2

--判断是否是空的RA
nullRA :: RAList a -> Bool
nullRA [] = True
nullRA _  = False 

--返回一个空的RAList
nilRA :: RAList a 
nilRA = []


