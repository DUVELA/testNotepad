import Data.Primitives.Views
import Data.Bits
import Data.String
import System

export
data Command : Type -> Type where
     PutStr : String -> Command ()
     GetLine : Command String
     Pure : ty -> Command ty
     Bind : Command a -> (a -> Command b) -> Command b

export
data ConsoleIO : Type -> Type where
     Quit : a -> ConsoleIO a
     Do : Command a -> (a -> Inf (ConsoleIO b)) -> ConsoleIO b
     Seq : Command () -> Inf (ConsoleIO b) -> ConsoleIO b

namespace CommandDo
   export
   (>>=) : Command a -> (a -> Command b) -> Command b
   (>>=) = Bind

   export
   (>>) : Command () -> (Inf (Command b)) -> Command b -- #1
   (>>) action next = Bind action (\_ => Force next) -- #2 

namespace ConsoleDo
   export
   (>>=) : Command a -> (a -> Inf (ConsoleIO b)) -> ConsoleIO b
   (>>=) = Do

   export
   (>>) : Command () -> Inf (ConsoleIO b) -> ConsoleIO b
   (>>) = Seq
data Fuel = Dry | More (Lazy Fuel)
data Input = Answer Int 
           | QuitCmd

runCommand : Command a -> IO a
runCommand (PutStr str) = putStr str
runCommand GetLine = getLine
runCommand (Pure val) = pure val
runCommand (Bind c f) = do res <- runCommand c
                           runCommand (f res)
run : Fuel -> ConsoleIO a -> IO (Maybe a)
run (More fuel) (Quit y) = pure (Just y)
run (More fuel) (Do y f) = do res <- runCommand y
                              run fuel (f res)
run (More fuel) (Seq y z) = do runCommand y
                               run fuel (Force z)
run Dry y = pure Nothing


randoms : Int -> Stream Int
randoms seed = let seed' = 1664525 * seed + 1013904223 in
                   (seed' `shiftR` 2) :: randoms seed'

arithInputs : Int -> Stream Int
arithInputs seed = map bound (randoms seed)
   where
      bound : Int -> Int
      bound num with (divides num 12)
        bound ((12 * div) + rem) | (DivBy div rem prf) = abs rem + 1

readInput : (prompt : String) -> Command Input
readInput prompt = do PutStr prompt
                      answer <- GetLine
                      if toLower answer == "quit"
                         then Pure QuitCmd
                         else Pure (Answer (cast answer))

mutual
   correct : Stream Int -> (score : Nat) -> ConsoleIO Nat
   correct nums score = 
      do PutStr "Correct!\n"
         quiz nums (score + 1)
   wrong : Stream Int -> Int -> (score : Nat) -> ConsoleIO Nat
   wrong nums ans score =
      do PutStr ("Wrong, the answer is " ++ show ans ++ "\n")
         quiz nums score
   quiz : Stream Int -> (score : Nat) -> ConsoleIO Nat
   quiz (num1 :: num2 :: nums) score = 
      do PutStr ("Score so far: " ++ show score ++ "\n")
         input <- readInput (show num1 ++ " * " ++ show num2 ++ "? ")
         case input of
              Answer answer => if answer == num1 * num2
                                  then correct nums score
                                  else wrong nums (num1 * num2) score
              QuitCmd => Quit score

forever : Fuel
forever = More forever

main : IO ()
main = do seed <- time
          Just score <- run forever (quiz (arithInputs (fromInteger seed)) 0)
               | Nothing => putStrLn "Ran out of fuel"
          putStrLn ("Final score: " ++ show score)

{- chatGPT
* 최상위 정의와 namespace 안의 정의가 충돌했나요?
네, 앞서 발생했던 Ambiguous elaboration은 그 문제였습니다.

#1 여기서는 다음 명령을 지연시킬 필요가 없습니다.
Bind는 다음 명령을 일반적인 Command b로 받습니다. 따라서 (>>)도 다음처럼 정의할 수 있습니다.
구분	다음 계산	이유
Command	Command b	단일 명령의 조합이며 Bind 자체가 일반 타입을 받음
ConsoleIO	Inf (ConsoleIO b)	다음 프로그램 계산을 지연시켜 무한한 실행을 허용

#2 Foce next. 컴파일러가 필요한 변환을 삽입한다고 함.
-}
