import Data.List (intercalate, sortBy)



data Inst =
  Push Integer | Add | Mult | Sub | Tru | Fals | Equ | Le | And | Neg | Fetch String | Store String | Noop |
  Branch Code Code | Loop Code Code
  deriving Show

type Code = [Inst]



-- Stack definition
data Values = IntV Integer | BoolV Bool
    deriving Show

type Stack = [Values]



-- State definition
type State = [(String, Values)]



-- Arithmetic and Boolean expressions

add :: Stack -> Stack
add (IntV x : IntV y : xs) = IntV(x + y):xs
add (BoolV _ : _ : _) = error "Run-time error"
add _ = error "Run-time error"

sub :: Stack -> Stack
sub (IntV x : IntV y : xs) = IntV(x - y):xs
sub (BoolV _ : _ : _) = error "Run-time error"
sub _ = error "Run-time error"

mult :: Stack -> Stack
mult (IntV x : IntV y : xs) = IntV(x * y):xs
mult (BoolV _ : _ : _) = error "Run-time error"
mult _ = error "Run-time error"

eq :: Stack -> Stack
eq (IntV x : IntV y : xs) = BoolV(x == y):xs
eq (BoolV x : BoolV y : xs) = BoolV(x == y):xs
eq (BoolV _ : _ : _) = error "Run-time error"
eq _ = error "Run-time error"

le :: Stack -> Stack
le (IntV x : IntV y : xs) = BoolV(x <= y):xs
le (BoolV _ : _ : _) = error "Run-time error"
le _ = error "Run-time error"

-- nao sei se e para fazer assim
myAnd :: Stack -> Stack
myAnd (BoolV x : BoolV y : xs) = BoolV (x && y) : xs
myAnd _ = error "Run-time error"

-- nao sei se e para fazer assim
neg :: Stack -> Stack
neg (BoolV x : xs) = BoolV (not x) : xs
neg _ = error "Run-time error"

push :: Values -> Stack -> Stack
push x xs = x:xs

fetch :: String -> Stack -> State -> Stack
fetch variable stack (x:xs) | variable == fst x = push (snd x) stack
                            | otherwise = fetch variable stack xs
fetch variable stack [] = error "Run-time error"

store :: String -> Stack -> State -> State
store variable stack [] = [(variable, head stack)]
store variable stack (x:xs) | variable == fst x = (variable, head stack) : xs
                            | otherwise = x : store variable stack xs


branch :: Code -> Code -> Stack -> State -> Code -> (Code, Stack, State)
branch c1 c2 stack state rest =
  case stack of
    (BoolV True : xs) -> run (c1 ++ rest, xs, state)
    (BoolV False : xs) -> run (c2 ++ rest, xs, state)
    _ -> error "Run-time error"

loop :: Code -> Code -> Stack -> State -> Code -> (Code, Stack, State)
loop c1 c2 stack state rest = run (c1 ++ [Branch (c2 ++ [Loop c1 c2]) [Noop]] ++ rest, stack, state)



-- Assembler
stack2Str :: Stack -> String
stack2Str [] = ""
stack2Str [x] = case x of
    IntV a -> show a
    BoolV a -> show a
stack2Str (x:xs) = case x of
    IntV a -> show a ++ "," ++ stack2Str xs
    BoolV a -> show a ++ "," ++ stack2Str xs

createEmptyStack :: Stack
createEmptyStack = []

createEmptyState :: State
createEmptyState = []

-- fst and snd return the first and second element of a tuple, respectively
state2Str :: State -> String
state2Str state = intercalate "," $ map pairToStr sortedState
  where
    pairToStr (var, value) = var ++ "=" ++ valueToStr value
    valueToStr (IntV n) = show n
    valueToStr (BoolV b) = show b
    sortedState = sortBy (\(var1, _) (var2, _) -> var1 `compare` var2) state



-- Write an interpreter for programs in the same machine, which given a list of in-structions (type defined as Code, i.e. type Code = [Inst]),
-- a stack (type defined as Stack) and that is initially empty, and a storage (type defined as State), runs the list of instructions
-- returning as ouput an empty code list, a stack and the output values in the storage.
run :: (Code, Stack, State) -> (Code, Stack, State)
run ([], stack, state) = ([], stack, state)
run (x:xs, stack, state) = case x of
    Push a -> run (xs, push (IntV a) stack, state)
    Add -> run (xs, add stack, state)
    Mult -> run (xs, mult stack, state)
    Sub -> run (xs, sub stack, state)
    Equ -> run (xs, eq stack, state)
    Le -> run (xs, le stack, state)
    Tru -> run (xs, push (BoolV True) stack, state)
    Fals -> run (xs, push (BoolV False) stack, state)
    And -> run (xs, myAnd stack, state)
    Neg -> run (xs, neg stack, state)
    Fetch a -> run (xs, fetch a stack state, state)
    Store a -> run (xs, tail stack, store a stack state)
    Noop -> run (xs, stack, state)
    Branch c1 c2 -> branch c1 c2 stack state xs
    Loop c1 c2 -> loop c1 c2 stack state xs





-- To help you test your assembler
testAssembler :: Code -> (String, String)
testAssembler code = (stack2Str stack, state2Str state)
    where (_,stack,state) = run(code, createEmptyStack, createEmptyState)


-- Examples
main :: IO ()
main = do
    print $ testAssembler [Push 10, Push 4, Push 3, Sub, Mult]
    print $ testAssembler [Fals, Push 3, Tru, Store "var", Store "a", Store "someVar"]
    print $ testAssembler [Fals, Store "var", Fetch "var"]
    print $ testAssembler [Push (-20), Tru, Fals]
    print $ testAssembler [Push (-20), Tru, Tru, Neg]
    print $ testAssembler [Push (-20), Tru, Tru, Neg, Equ]
    print $ testAssembler [Push (-20), Push (-21), Le]
    print $ testAssembler [Push 5, Store "x", Push 1, Fetch "x", Sub, Store "x"]
    -- print $ ("Testando excecoes 1: ")
    -- print $ testAssembler [Push 1, Push 2, And]
    -- print $ ("Testando excecoes 2: ")
    -- print $ testAssembler [Tru, Tru, Store "y", Fetch "x", Tru]
    print $ testAssembler [Push 10,Store "i",Push 1,Store "fact",Loop [Push 1,Fetch "i",Equ,Neg] [Fetch "i",Fetch "fact",Mult,Store "fact",Push 1,Fetch "i",Sub,Store "i"]]



-- Examples:
-- testAssembler [Push 10,Push 4,Push 3,Sub,Mult] == ("-10","")
-- testAssembler [Fals,Push 3,Tru,Store "var",Store "a", Store "someVar"] == ("","a=3,someVar=False,var=True")
-- testAssembler [Fals,Store "var",Fetch "var"] == ("False","var=False")
-- testAssembler [Push (-20),Tru,Fals] == ("False,True,-20","")
-- testAssembler [Push (-20),Tru,Tru,Neg] == ("False,True,-20","")
-- testAssembler [Push (-20),Tru,Tru,Neg,Equ] == ("False,-20","")
-- testAssembler [Push (-20),Push (-21), Le] == ("True","")
-- testAssembler [Push 5,Store "x",Push 1,Fetch "x",Sub,Store "x"] == ("","x=4")
-- If you test:
-- testAssembler [Push 1,Push 2,And]
-- You should get an exception with the string: "Run-time error"
-- If you test:
-- testAssembler [Tru,Tru,Store "y", Fetch "x",Tru]
-- You should get an exception with the string: "Run-time error"

-- testAssembler [Push 10,Store "i",Push 1,Store "fact",Loop [Push 1,Fetch "i",Equ,Neg] [Fetch "i",Fetch "fact",Mult,Store "fact",Push 1,Fetch "i",Sub,Store "i"]] == ("","fact=3628800,i=1")



-- To help you test your parser
-- testParser :: String -> (String, String)
-- testParser programCode = (stack2Str stack, store2Str store)
--   where (_,stack,store) = run(compile (parse programCode), createEmptyStack, createEmptyStore)

-- Examples:
-- testParser "x := 5; x := x - 1;" == ("","x=4")
-- testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;" == ("","y=2")
-- testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)" == ("","x=1")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("","x=2")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("","x=2,z=4")
-- testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("","x=2,y=-10,z=6")
-- testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("","fact=3628800,i=1")
