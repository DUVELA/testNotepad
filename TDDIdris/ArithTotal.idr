import Data.Primitives.Views
import Data.Bits
import System
%default total

data InfIO : Type where
     Do : IO a -> (a -> Inf InfIO) -> InfIO
(>>=) : IO a -> (a -> Inf InfIO) -> InfIO
(>>=) = Do
(>>) : IO a -> Inf InfIO -> InfIO
(>>) action next = Do action (\_ => next)
data Fuel = Dry | More (Lazy Fuel)
run : Fuel -> InfIO -> IO ()
run (More fuel) (Do c f) = do res <- c
                              run fuel (f res)
run Dry y = putStrLn "Out of fuel"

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
partial
forever : Fuel
forever = More forever
partial
main : IO ()
main = do seed <- time
          run forever (quiz (arithInputs (fromInteger seed)) 0)

{- 
quiz 에러 = %default total 가 있어서.
검색해서 보니 
구글 AI 답변 : 
추가한 (>>)의 두 번째 Type 이 InfIO 면 지연 평가를 위한 Delay 를 자동으로 넣어주지 못 함.
해결방법 (>>)의 두 번째 인자 타입을 Inf InfIO로 수정해 주세요. (Idris 2를 사용 중이시라면 (>>) 정의 자체를 지우거나 아래처럼 수정해야 합니다.)

라이브러리의 test 코드에서도 Inf InfIO로 되어있었다.
-}
