data State : (stateType : Type) -> Type -> Type where
   Get : State stateType stateType
   Put : stateType -> State stateType ()
   Pure : ty -> State stateType ty
   Bind : State stateType a -> (a -> State stateType b) -> State stateType b

get : State stateType stateType
get = Get

put : stateType -> State stateType ()
put = Put

pure : ty -> State stateType ty
pure = Pure

bind : State stateType a -> (a -> State stateType b) -> State stateType b
bind = Bind

(>>=) : State stateType a -> (a -> State stateType b) -> State stateType b
(>>=) = Bind

(>>) : State stateType a -> (State stateType b) -> State stateType b
(>>) first second = first >>= \_ => second

mutual
   Functor (State stateType) where
      map func x = do val <- x
                      pure (func val)   

   Applicative (State stateType) where
      pure = Pure
      (<*>) f a = Bind f (\f' =>
                  Bind a (\a' =>
                  Pure (f' a')))
   Monad (State stateType) where
      (>>=) = Bind
      join x = Bind x id -- #1

runState : State stateType a -> (st : stateType) -> (a, stateType)
runState Get st = (st, st)
runState (Put newState) st = ((), newState)
runState (Pure x) st = (x, st)
runState (Bind cmd prog) st = let (val, nextState) = runState cmd st in
                                   runState (prog val) nextState

addIfPositive : Integer -> State Integer Bool
addIfPositive val = do when (val > 0) $
                            do current <- get
                               put (current + val)
                       pure (val > 0)

addPositives : List Integer -> State Integer Nat
addPositives vals = do added <- traverse addIfPositive vals
                       pure (length (filter id added))

{-
#1 mutual 밖의 (>>=) 와의 문제인지 에러가 남.
chatGPT가 Prelude의 Monad 정의를 확인해보라며 제시한 방법. 
 -}
