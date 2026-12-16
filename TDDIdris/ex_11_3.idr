import Data.Primitives.Views
import Data.Bits
import Data.String
import System
import System.File.Error -- #1
import System.File.ReadWrite

export
data Command : Type -> Type where
     PutStr : String -> Command ()
     GetLine : Command String
     Pure : ty -> Command ty
     Bind : Command a -> (a -> Command b) -> Command b
     ReadFile : String -> Command(Either FileError String)
     WriteFile : String -> String -> Command (Either FileError ())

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
data Fuel = Dry | More (Lazy Main.Fuel)
data Input = Answer Int 
           | QuitCmd
data ShellCommand
   = Cat String
   | Copy String String
   | Exit
   | Invalid String

runCommand : Command a -> IO a
runCommand (PutStr str) = putStr str
runCommand GetLine = getLine
runCommand (ReadFile str) = readFile str
runCommand (WriteFile str1 str2) = writeFile str1 str2
runCommand (Pure val) = pure val
runCommand (Bind c f) = do res <- runCommand c
                           runCommand (f res)
run : Main.Fuel -> ConsoleIO a -> IO (Maybe a)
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

parseCommand : (command : String) -> Command ShellCommand
parseCommand command = case words command of
                            ["exit"] => Pure Exit
                            ["cat", filename] => Pure (Cat filename)
                            ["copy", source, destination] => Pure (Copy source destination)
                            _ => Pure (Invalid command)

mutual
   correct : Stream Int -> (score : Nat) -> (try : Nat) -> ConsoleIO (Nat, Nat)
   correct nums score try = 
      do PutStr "Correct!\n"
         quiz nums (score + 1) (try + 1)
   wrong : Stream Int -> Int -> (score : Nat) -> (try : Nat) -> ConsoleIO (Nat, Nat)
   wrong nums ans score try =
      do PutStr ("Wrong, the answer is " ++ show ans ++ "\n")
         quiz nums score (try + 1)
   quiz : Stream Int -> (score : Nat) -> (try : Nat) -> ConsoleIO (Nat, Nat)
   quiz (num1 :: num2 :: nums) score try = 
      do PutStr ("Score so far: " ++ show score ++ " / " ++ show try ++ "\n")
         input <- readInput (show num1 ++ " * " ++ show num2 ++ "? ")
         case input of
              Answer answer => if answer == num1 * num2
                                  then correct nums score try
                                  else wrong nums (num1 * num2) score try
              QuitCmd => Quit (score, try)

mutual
   ||| 유효한 명령어 : exit, cat, copy.
   shell : ConsoleIO ()
   shell = do
      PutStr "shell> "
      input <- GetLine
      parsed <- parseCommand input
      processCommand parsed
   processCommand : ShellCommand -> ConsoleIO ()   
   processCommand Exit = Quit ()
   processCommand (Invalid str) = do PutStr ("Invalid command: " ++ show str)
                                     PutStr "\n"
                                     shell
   processCommand (Cat str) = 
      do result <- ReadFile str
         case result of
              Right contents => do PutStr contents
                                   PutStr "\n"
                                   shell
              Left _ => do PutStr "File read error\n"
                           shell
   processCommand (Copy str str1) = 
      do copyResult <- ReadFile str
         case copyResult of
            Right contents =>
               do writeResult <- WriteFile str1 contents
                  case writeResult of
                     Right () => do PutStr "Copy success\n"
                                    shell
                     Left _ => do PutStr "writeResult error\n"
                                  shell
            Left _ => do PutStr "Copy Faile\n"
                         shell

forever : Main.Fuel
forever = More forever

||| mainShell은 cat, copy를 확인하기위해 chatGPT가 알려준 방법으로 만들었다.
mainShell : IO ()
mainShell = ignore (run forever shell)

|||main은 quiz 풀이를 하는 부분이다.
main : IO ()
main = do seed <- time
          Just score <- run forever (quiz (arithInputs (fromInteger seed)) 0 0)
               | Nothing => putStrLn "Ran out of fuel"
          putStrLn ("Final score: " ++ show (fst score) ++ " / " ++ show (snd score))
