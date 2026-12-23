import Control.Monad.State

data Tree a = Empty
            | Node (Tree a) a (Tree a)

treeLabelWith : Tree a -> State (Stream labelType) (Tree (labelType, a))
treeLabelWith Empty = pure Empty
treeLabelWith (Node left val right) 
   = do left_labelled <- treeLabelWith left
        (this :: rest) <- get
        put rest
        right_labelled <- treeLabelWith right
        pure (Node left_labelled (this, val) right_labelled)

treeLabel : Tree a -> Tree (Integer, a)
treeLabel tree = evalState [1..] (treeLabelWith tree) 

flatten : Tree a -> List a
flatten Empty = []
flatten (Node left val right) = flatten left ++ val :: flatten right

update: (stateType -> stateType) -> State stateType ()
update f = do
   current <- get
   put (f current)

countEmpty : Tree a -> State Nat()
countEmpty Empty = update (+1) -- #1
countEmpty (Node left val right) = do
   countEmpty left
   countEmpty right

increase : Nat -> State Nat ()
increase x = update (+x)

incEmpty : (Nat, Nat) -> (Nat, Nat)
incEmpty (emptyCount, nodeCount) = (emptyCount + 1, nodeCount)

incNode : (Nat, Nat) -> (Nat, Nat)
incNode (emptyCount, nodeCount) = (emptyCount, nodeCount + 1)

countEmptyNode : Tree a -> State (Nat, Nat) () 
countEmptyNode Empty = update(incEmpty) -- #2
countEmptyNode (Node left val right) = do
   update(incNode)
   countEmptyNode left
   countEmptyNode right

testTree : Tree String
testTree = Node (Node (Node Empty "Jim" Empty) "Fred"
                      (Node Empty "Sheila" Empty)) "Alice"
                (Node Empty "Bob" (Node Empty "Eve" Empty))

singleTree : Tree String
singleTree = Node Empty "A" Empty

emptyTree : Tree String
emptyTree = Empty

{-
#1 상태를 업데이트 해줘야 하는데 pure ()를 하면 업데이트가 없음.
#2 즉, 숫자 하나를 증가시키는 것이 아니라 쌍을 받아서 새로운 쌍을 반환하는 함수가 필요합니다.
-}
