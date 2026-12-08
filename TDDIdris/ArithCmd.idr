data Command : Type -> Type where
     PutStr : String -> Command ()
     GetLine : Command String
data ConsoleIO : Type -> Type where
     Quit : a -> ConsoleIO a
     Do : Command a -> (a -> Inf (ConsoleIO b)) -> ConsoleIO b
     Seq : Command () -> Inf (ConsoleIO b) -> ConsoleIO b
(>>=) : Command a -> (a -> Inf (ConsoleIO b)) -> ConsoleIO b
(>>=) = Do
(>>) : Command () -> Inf (ConsoleIO b) -> ConsoleIO b
(>>) = Seq
data Fuel = Dry | More (Lazy Fuel)

runCommand : Command a -> IO a
runCommand (PutStr str) = putStr str
runCommand GetLine = getLine
run : Fuel -> ConsoleIO a -> IO (Maybe a)
run (More fuel) (Quit y) = pure (Just y)
run (More fuel) (Do y f) = do res <- runCommand y
                              run fuel (f res)
run (More fuel) (Seq y z) = do runCommand y
                               run fuel (Force z)
run Dry y = pure Nothing

{- 
run (More fuel) (Seq y z) = do runCommand y
                               run fuel (Force z)
RunIO 와 비교
     Seq : IO () -> Inf (RunIO b) -> RunIO b
ConsoleIO
     Seq : Command () -> Inf (ConsoleIO b) -> ConsoleIO b
그리고 runCommand : Command a -> IO a
RunIO 때와 다르게 Command () 로 시작해서.
처음엔 아무 생각 없이 y로 썼고, 아랫줄을 잘못 쓴 줄 알았는데 ChatGPT가. do 다음 y 가 잘못 됐다고 알려줌. 
지금 보니 Do 에서도 runCommand y 로 썼네.
-}
