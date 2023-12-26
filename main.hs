module Main where

import Compiler
import Tests

main :: IO ()
main = do 
    -- runAllTests
    
    -- test stack
    let s1 = push (IntV 9) (push (IntV 3) (push (IntV 3) createEmptyStack))
    -- test state
    let s2 = [("x", IntV 0), ("y", BoolV True)]

    -- test add
    let s3 = add s1

    -- test sub
    let s4 = sub s1

    -- test mult
    let s5 = mult s1

    -- test eq
    let s6 = eq s1

    -- test le
    let s7 = le s1

    -- test push
    let s8 = push (IntV 9) (push (IntV 3) (push (IntV 3) createEmptyStack))

    -- test stack2Str
    let s9 = stack2Str s1

    -- test createEmptyStack
    let s10 = createEmptyStack

    -- test createEmptyState
    let s11 = createEmptyState

    -- test store2Str
    let s12 = state2Str s2

    -- test fetch
    let s13 = fetch "x" s1 s2

    -- test store
    let s14 = store "x" s1 s2

    -- test run
    let s15 = run ([], s1, s2)


    putStrLn "Hello, Haskell!"




-- Write an interpreter for programs in the same machine, which given a list of in-structions (type defined as Code, i.e. type Code = [Inst]),
-- a stack (type defined as Stack) and that is initially empty, and a storage (type defined as State), runs the list of instructions
-- returning as ouput an empty code list, a stack and the output values in the storage.
--run :: (Code, Stack, State) -> (Code, Stack, State)
