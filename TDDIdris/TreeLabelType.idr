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

(>>) : State stateType a -> State stateType b -> State stateType b
first >> second = first >>= \_ => second 
-- (>>) first second = Bind first (\_ => second) -- #1
{-
#1
Main> (+) 1 2
3
 -}
