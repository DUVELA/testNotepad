import Data.Primitives.Views
import Data.Bits
import Data.String
import System

data InfIO : Type where
     Do : IO a -> (a -> Inf InfIO) -> InfIO
     Seq : IO () -> Inf InfIO -> InfIO

data Fuel = Dry | More (Lazy Fuel)

run : Fuel -> InfIO -> IO ()
run Dry (Do x f) = putStrLn "Out of fule"
run Dry (Seq x y) = putStrLn "Out of fule"
run (More fuel) (Do c next) = do res <- c
                                 run fuel (next res)
run (More fuel) (Seq c next) = do c
                                  run fuel (Force next)

(>>=) : IO a -> (a -> Inf InfIO) -> InfIO
(>>=) = Do
(>>) : IO () -> Inf InfIO -> InfIO
(>>) = Seq

quiz : Stream Int -> (score : Nat) -> InfIO
quiz (num1 :: num2 :: nums) score 
   = do putStrLn ("Score so farL : " ++ show score)
        putStr (show num1 ++ " * " ++ show num2 ++ "? ")
        answer <- getLine
        if (cast answer == num1 * num2)
            then do putStrLn "Correct!"
                    quiz nums (score + 1)
            else do putStrLn ("Wrong, whe answer is " ++ show (num1 * num2))
                    quiz nums score

randoms : Int -> Stream Int
randoms seed = let seed' = 1664525 * seed + 1013904223 in
                   (seed' `shiftR` 2) :: randoms seed'

arithInputs : Int -> Stream Int
arithInputs seed = map bound (randoms seed)
   where
      bound : Int -> Int
      bound num with (divides num 12)
        bound ((12 * div) + rem) | (DivBy div rem prf) = abs rem + 1

totalREPL : (prompt : String) -> (action : String -> String) -> InfIO
totalREPL prompt action = do putStr prompt
                             answer <- getLine
                             putStrLn (action answer)
                             totalREPL prompt action

forever : Fuel
forever = More forever

main : IO ()
main = do seed <- time
          run forever (quiz (arithInputs (fromInteger seed)) 0)

{-
기존 방식이면
(>>) : IO () -> Inf InfIO -> InfIO
(>>) action next = Do action (\_ => next)

Main> :total quiz
Main.quiz is possibly not terminating due to recursive path Main.quiz
Main> :total totalREPL
Main.totalREPL is possibly not terminating due to recursive path Main.totalREPL
-}
