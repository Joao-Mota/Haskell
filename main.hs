import Data.List (intercalate, sortBy)
import Data.Char (isDigit, isLower)
import Debug.Trace (trace)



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
loop c1 c2 stack state rest =
    run (c1 ++ [Branch (c2 ++ [Loop c1 c2]) [Noop]] ++ rest, stack, state)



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
run (x:xs, stack, state) =
    case x of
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





-- Part 2

-- TODO: Define the Values Aexp, Bexp, Stm, and Program

data Aexp =
  Var String |
  Num Integer |
  AddP Aexp Aexp |
  SubP Aexp Aexp |
  MulP Aexp Aexp |
  NegP Aexp
  deriving Show

data Bexp =
  TrueB |
  FalseB |
  NotEq Bexp |
  EqP Aexp Aexp |
  EqBool Bexp Bexp |
  LeP Aexp Aexp |
  AndB Bexp Bexp
  deriving Show

data Stm =
  Assign String Aexp |
  If Bexp [Stm] [Stm] |
  While Bexp [Stm]
  deriving Show

type Program = [Stm]

-- compA :: Aexp -> Code
compA :: Aexp -> Code
compA (Var x) = [Fetch x]
compA (Num n) = [Push n]
compA (AddP e1 e2) = compA e1 ++ compA e2 ++ [Add]
compA (SubP e1 e2) = compA e2 ++ compA e1 ++ [Sub]
compA (MulP e1 e2) = compA e1 ++ compA e2 ++ [Mult]
compA (NegP e) = compA e ++ [Neg]  -- Add this line


-- compB :: Bexp -> Code
compB :: Bexp -> Code
compB TrueB = [Tru]
compB FalseB = [Fals]
compB (NotEq e) = compB e ++ [Neg]
compB (EqP e1 e2) = compA e1 ++ compA e2 ++ [Equ]
compB (LeP e1 e2) = compA e1 ++ compA e2 ++ [Le]
compB (AndB e1 e2) = compB e1 ++ compB e2 ++ [And]
compB (EqBool e1 e2) = compB e1 ++ compB e2 ++ [Equ]



-- compile :: Program -> Code
compile :: Program -> Code
compile = concatMap compS

-- compS :: Stm -> Code
compS :: Stm -> Code
compS (Assign var expr) = compA expr ++ [Store var]
compS (If cond s1 s2) = compB cond ++ [Branch (compSs s1) (compSs s2)]
compS (While cond body) = [Loop (compB cond) (compSs body ++ [Noop])]

-- compSs :: [Stm] -> Code
compSs :: [Stm] -> Code
compSs [] = []
compSs (stmt:rest) = compS stmt ++ compSs rest




lexer :: String -> [String]
lexer = words . concatMap (\c -> if c `elem` ";()" then [' ', c, ' '] else [c])


parseProgram :: [String] -> ([Stm], [String])
parseProgram [] = ([], [])
parseProgram ("if":rest) =
  let (condition, rest1) = parseBexp rest
      (thenBranch, rest2) = trace (head rest1) parseProgram rest1
      (elseBranch, rest3) = parseProgram rest2
  in ([If condition thenBranch elseBranch], rest3)
parseProgram ("while":rest) =
  let (condition, rest1) = parseBexp rest
      (body, rest2) = parseProgram rest1
  in ([While condition body], rest2)
parseProgram (var:":=":rest) =
  let (expression, rest1) = parseAexp rest
  in case rest1 of
      (";":rest2) ->
        let (nextStatements, rest3) = parseProgram rest2
        in (Assign var expression : nextStatements, rest3)
      ("":rest2) ->
        parseProgram rest2
      _ -> trace (getFirstElement rest1) error "Parse error: missing ';'"
parseProgram (";":rest) = parseProgram rest -- Ignore semicolons
parseProgram rest =
  let (stmt, rest1) = parseStm rest
      (nextStatements, rest2) = parseProgram rest1
  in (stmt : nextStatements, rest2)

getFirstElement :: [a] -> a
getFirstElement [] = error "Empty list"
getFirstElement (x:_) = x

-- parseStm :: [String] -> (Stm, [String])
parseStm :: [String] -> (Stm, [String])
parseStm ("if":rest) =
  let (condition, rest1) = parseBexp rest
      (thenBranch, rest2) = parseProgram rest1
      (elseBranch, rest3) = parseProgram rest2
  in (If condition thenBranch elseBranch, rest3)
parseStm ("while":rest) =
  let (condition, rest1) = parseBexp rest
      (body, rest2) = parseProgram rest1
  in (While condition body, rest2)
parseStm (var:":=":rest) =
  let (expression, rest1) = parseAexp rest
  in (Assign var expression, rest1)
parseStm rest = error "Parse error: invalid statement"



-- The main parse function to be used
parse :: String -> Program
parse input =
  case lexer input of
    [] -> []
    tokens -> let (parsedProgram, _) = parseProgram tokens in parsedProgram


parseVar :: String -> [String] -> (Aexp, [String])
parseVar var rest =
  case rest of
    ("-":num:rest1) | all isDigit num ->
      (SubP (Var var) (Num (read num)), rest1)
    _ -> (Var var, rest)

parseVar :: String -> [String] -> (Aexp, [String])
parseVar var rest =
  case rest of
    ("-":num:rest1) | all isDigit num ->
      (SubP (Var var) (Num (read num)), rest1)
    _ -> (Var var, rest)


parseAexp :: [String] -> (Aexp, [String])
parseAexp [] = error "Parse error: unexpected end of input in arithmetic expression"
parseAexp ("(":rest) =
  let (e, rest1) = parseAexp rest
  in case rest1 of
       (")":rest2) -> (e, rest2)
       (e2:rest2) -> parseAexp (e2:rest2)
       _ -> error "Parse error: missing ')'"
parseAexp (x:rest)
  | all isDigit x =
    case reads x of
      [n] -> (Num (fst n), rest)
      _   -> error $ "Parse error: invalid numeric constant '" ++ x ++ "'"
  | isLower (head x) =
    let (varExp, rest1) = parseVar x rest
    in case rest1 of
         (op:rest2) | op `elem` ["+", "-", "*"] ->
           let (nextExp, rest3) = parseAexp rest2
               binOp = case op of
                 "+" -> AddP
                 "-" -> SubP
                 "*" -> MulP
                 _ -> error "Parse error: invalid operator"
           in (binOp varExp nextExp, rest3)
         _ -> (varExp, rest1)
  | otherwise = error $ "Parse error: invalid arithmetic expression '" ++ x ++ "'"



-- parseBexp :: [String] -> (Bexp, [String])
parseBexp :: [String] -> (Bexp, [String])
parseBexp ("not":rest) =
  let (b, rest1) = parseBexp rest
  in (NotEq b, rest1)
parseBexp ("True":rest) = (TrueB, rest)
parseBexp ("False":rest) = (FalseB, rest)
parseBexp ("and":rest) =
  let (e1, rest1) = parseBexp rest
      (e2, rest2) = parseBexp rest1
  in (AndB e1 e2, rest2)
parseBexp ("(":rest) =
  let (e, rest1) = parseBexp rest
  in case rest1 of
       (")":rest2) -> (e, rest2)
       (e2:rest2) -> parseBexp (e2:rest2)
       _ -> error "Parse error: missing ')'"
parseBexp (")":rest) =
  let (e, rest1) = parseBexp rest
  in parseBexp rest
parseBexp input =
  let (e1, rest1) = parseAexp input
  in case rest1 of
       ("==":r) ->
         let (e2, rest2) = parseAexp r
         in (EqP e1 e2, rest2)
       ("<=":r) ->
         let (e2, rest2) = parseAexp r
         in (LeP e1 e2, rest2)
       _ -> error  "Parse error: invalid boolean expression"






-- store2Str :: State -> String
store2Str :: State -> String
store2Str state = intercalate "," $ map pairToStr sortedState
  where
    pairToStr (var, value) = var ++ "=" ++ valueToStr value
    valueToStr (IntV n) = show n
    valueToStr (BoolV b) = show b
    sortedState = sortBy (\(var1, _) (var2, _) -> var1 `compare` var2) state


-- createEmptyStore :: State
createEmptyStore :: State
createEmptyStore = []

-- Test Assembler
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







-- To help you test your assembler
testAssembler :: Code -> (String, String)
testAssembler code = (stack2Str stack, state2Str state)
    where (_,stack,state) = run(code, createEmptyStack, createEmptyState)



-- To help you test your parser
testParser :: String -> (String, String)
testParser programCode = (stack2Str stack, store2Str store)
    where (_,stack,store) = run(compile (parse programCode), createEmptyStack, createEmptyStore)
-- Test Parser
-- Examples:
-- testParser "x := 5; x := x - 1;" == ("","x=4")
-- testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;" == ("","y=2")
-- testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)" == ("","x=1")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("","x=2")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("","x=2,z=4")
-- testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("","x=2,y=-10,z=6")
-- testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("","fact=3628800,i=1")


-- Examples
main :: IO ()
main = do

    putStrLn "Test Assembler"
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

    -- add new lines to separate the tests
    putStrLn ""

    putStrLn "Test Parser"
    print $ testParser "x := 5; x := x - 1;"
    print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;"
    print $ testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;)"
    print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;"
    print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;"
    print $ testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);"

    -- print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" 

    -- print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" 

