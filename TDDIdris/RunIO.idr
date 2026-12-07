data RunIO : Type -> Type where
     Quit : a -> RunIO a
     Do : IO a -> (a -> Inf (RunIO b)) -> RunIO b
     Seq : IO () -> Inf (RunIO b) -> RunIO b
(>>=) : IO a -> (a -> Inf (RunIO b)) -> RunIO b
(>>=) = Do
(>>) : IO () -> Inf (RunIO b) -> RunIO b
(>>) = Seq

data Fuel = Dry | More (Lazy Fuel)
run : Fuel -> RunIO a -> IO (Maybe a)
run (More fuel) (Quit y) = pure (Just y)
run (More fuel) (Do y f) = do res <- y
                              run fuel (f res)
run (More fuel) (Seq y z) = do y
                               run fuel (Force z)
run Dry runIO = pure Nothing


greet : RunIO ()
greet = do putStr "Enter your name: "
           name <- getLine
           if name == ""
              then do putStrLn "Bye bye!"
                      Quit ()
              else do putStrLn ("Hello " ++ name)
                      greet

partial
forever : Fuel
forever = More forever

partial
main : IO ()
main = do ignore $ run forever greet
          pure ()
