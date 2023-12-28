module Main where

import Debug.Trace
import Data.List (intercalate, sortBy, isPrefixOf)
import Text.Read (readMaybe)
import Numeric (readSigned, readDec)
import Text.Parsec.String (Parser)
import Data.Char (isDigit, isAlphaNum, isSpace)
import Text.Parsec ((<|>), char, digit, lower, many1, spaces, string, between)
import qualified Text.Parsec as P



-- Part 1: Assembler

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
type StateDef = [(String, Values)]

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

myAnd :: Stack -> Stack
myAnd (BoolV x : BoolV y : xs) = BoolV (x && y) : xs
myAnd _ = error "Run-time error"

neg :: Stack -> Stack
neg (BoolV x : xs) = BoolV (not x) : xs
neg _ = error "Run-time error"

push :: Values -> Stack -> Stack
push x xs = x:xs

fetch :: String -> Stack -> StateDef -> Stack
fetch variable stack (x:xs) | variable == fst x = push (snd x) stack
                            | otherwise = fetch variable stack xs
fetch variable stack [] = error "Run-time error"

store :: String -> Stack -> StateDef -> StateDef
store variable stack [] = [(variable, head stack)]
store variable stack (x:xs) | variable == fst x = (variable, head stack) : xs
                            | otherwise = x : store variable stack xs

branch :: Code -> Code -> Stack -> StateDef -> Code -> (Code, Stack, StateDef)
branch c1 c2 stack state rest =
  case stack of
    (BoolV True : xs) -> run (c1 ++ rest, xs, state)
    (BoolV False : xs) -> run (c2 ++ rest, xs, state)
    _ -> error "Run-time error"

loop :: Code -> Code -> Stack -> StateDef -> Code -> (Code, Stack, StateDef)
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

createEmptyState :: StateDef
createEmptyState = []

state2Str :: StateDef -> String
state2Str state = intercalate "," $ map pairToStr sortedState
  where
    pairToStr (var, value) = var ++ "=" ++ valueToStr value
    valueToStr (IntV n) = show n
    valueToStr (BoolV b) = show b
    sortedState = sortBy (\(var1, _) (var2, _) -> var1 `compare` var2) state

run :: (Code, Stack, StateDef) -> (Code, Stack, StateDef)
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

-- Part 2: Parser
data ImperativeAexp
  = VarAexp String
  | NumAexp Integer
  | AddAexp ImperativeAexp ImperativeAexp
  | SubAexp ImperativeAexp ImperativeAexp
  | MulAexp ImperativeAexp ImperativeAexp
  deriving Show

data ImperativeBexp
  = TrueBexp
  | FalseBexp
  | EqBexp ImperativeAexp ImperativeAexp
  | NotBexp ImperativeBexp
  deriving Show

data ImperativeStm
  = AssignStm String ImperativeAexp
  | SeqStm [ImperativeStm]
  | IfStm ImperativeBexp [ImperativeStm] [ImperativeStm]
  | WhileStm ImperativeBexp [ImperativeStm]
  deriving Show




compA :: ImperativeAexp -> Code
compA (VarAexp x) = [Fetch x]
compA (NumAexp n) = [Push n]
compA (AddAexp a1 a2) = compA a1 ++ compA a2 ++ [Add]
compA (SubAexp a1 a2) = compA a1 ++ compA a2 ++ [Sub]
compA (MulAexp a1 a2) = compA a1 ++ compA a2 ++ [Mult]

compB :: ImperativeBexp -> Code
compB TrueBexp = [Tru]
compB FalseBexp = [Fals]
compB (EqBexp a1 a2) = compA a1 ++ compA a2 ++ [Equ]
compB (NotBexp b) = compB b ++ [Neg]

compile :: [ImperativeStm] -> Code
compile [] = []
compile (stm:stmts) =
  case stm of
    AssignStm var aexp -> compA aexp ++ [Store var] ++ compile stmts
    SeqStm stms -> compile stms ++ compile stmts  -- Modify this line
    IfStm bexp stm1 stm2 ->
      let
        trueBranch = compile stm1
        falseBranch = compile stm2
      in
        compB bexp ++ [Branch trueBranch falseBranch] ++ compile stmts
    WhileStm bexp stm' ->
      let
        loopBody = compile stm' ++ [Noop]
      in
        [Loop (compB bexp) loopBody] ++ compile stmts




lexer :: String -> IO [String]
lexer input = do
  let tokens = words $ concatMap fixSymbols input
  putStrLn $ "Tokens: " ++ show tokens
  return tokens
  where
    fixSymbols :: Char -> String
    fixSymbols c
        | c `elem` "+-*/()=" = [' ', c, ' ']
        | c == ';' = [';', ' ']
        | isAlphaNum c || c == '_' = [c]
        | isSpace c = []
        | otherwise = error $ "Unexpected character: " ++ [c]







aexpParser :: Parser ImperativeAexp
aexpParser = P.chainl1 term addOrSubOp

term :: Parser ImperativeAexp
term = P.chainl1 factor mulOp

factor :: Parser ImperativeAexp
factor = P.choice
  [ atom
  , NumAexp <$> integer
  , P.try (parens aexpParser)
  ]



atom :: Parser ImperativeAexp
atom = P.choice
  [ NumAexp <$> integer
  , VarAexp <$> identifier
  , parens aexpParser
  ]



addOrSubOp :: Parser (ImperativeAexp -> ImperativeAexp -> ImperativeAexp)
addOrSubOp = P.choice
  [ AddAexp <$ symbol "+"
  , SubAexp <$ symbol "-" <* P.spaces
  ]


mulOp :: Parser (ImperativeAexp -> ImperativeAexp -> ImperativeAexp)
mulOp = P.choice
  [ MulAexp <$ symbol "*"
  ]

bexpParser :: Parser ImperativeBexp
bexpParser = P.choice
  [ TrueBexp <$ symbol "True"
  , FalseBexp <$ symbol "False"
  , EqBexp <$> aexpParser <* symbol "==" <*> aexpParser
  , NotBexp <$ symbol "not" <*> bexpParser
  ]

stmParser :: Parser [ImperativeStm]
stmParser = P.choice
  [ P.try (P.sepBy1 statement (symbol ";")) <|> pure []  -- Allow zero or more statements
  ]



statement :: Parser ImperativeStm
statement = P.choice
  [ AssignStm <$> identifier <* symbol ":=" <*> aexpParser <* symbol ";"
  , SeqStm <$> P.sepBy statement (symbol ";")
  , IfStm <$ symbol "if" <*> bexpParser <* symbol "then" <*> stmParser <* symbol "else" <*> stmParser
  , WhileStm <$ symbol "while" <*> bexpParser <* symbol "do" <*> stmParser
  ]



identifier :: Parser String
identifier = P.many1 (P.alphaNum <|> P.char '_') <* P.spaces


integer :: Parser Integer
integer = do
  sign <- P.option ' ' (P.char '-')
  digits <- P.many1 P.digit
  let numberStr = sign : digits
  case readSigned readDec numberStr of
    [(n, "")] -> return n
    _ -> P.unexpected $ "Invalid integer: " ++ numberStr




parens :: Parser a -> Parser a
parens = between (P.char '(') (P.char ')')

symbol :: String -> Parser String
symbol s = P.try (P.string s <* P.spaces)



parse :: String -> [ImperativeStm]
parse input =
    case P.parse stmParser "" input of
        Left err -> trace ("Parse error: " ++ show err) $ error $ "Parse error: " ++ show err
        Right result -> trace ("Parsed statements: " ++ show result) result




-- Part 3: Test

testAssembler :: Code -> (String, String)
testAssembler code = (stack2Str stack, state2Str state)
    where (_,stack,state) = run(code, createEmptyStack, createEmptyState)

testParser :: String -> (String, String)
testParser programCode = (stack2Str stack, state2Str state)
    where (_,stack,state) = run(compile (parse programCode), createEmptyStack, createEmptyState)


    -- Examples:
-- testParser "x := 5; x := x - 1;" == ("","x=4")
-- testParser "x := 0 - 2;" == ("","x=-2")
-- testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;" == ("","y=2")
-- testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;);" == ("","x=1")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;" == ("","x=2")
-- testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;" == ("","x=2,z=4")
-- testParser "x := 44; if x <= 43 then x := 1; else (x := 33; x := x+1;); y := x*2;" == ("","x=34,y=68")
-- testParser "x := 42; if x <= 43 then (x := 33; x := x+1;) else x := 1;" == ("","x=34")
-- testParser "if (1 == 0+1 = 2+1 == 3) then x := 1; else x := 2;" == ("","x=1")
-- testParser "if (1 == 0+1 = (2+1 == 4)) then x := 1; else x := 2;" == ("","x=2")
-- testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);" == ("","x=2,y=-10,z=6")
-- testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);" == ("","fact=3628800,i=1")

main :: IO ()
main = do

    putStrLn "Test Assembler"

    putStrLn "Teste 1: "
    print $ testAssembler [Push 10, Push 4, Push 3, Sub, Mult]
    putStrLn ""

    putStrLn "Teste 2: "
    print $ testAssembler [Fals, Push 3, Tru, Store "var", Store "a", Store "someVar"]
    putStrLn ""

    putStrLn "Teste 3: "
    print $ testAssembler [Fals, Store "var", Fetch "var"]
    putStrLn ""

    putStrLn "Teste 4: "
    print $ testAssembler [Push (-20), Tru, Fals]
    putStrLn ""

    putStrLn "Teste 5: "
    print $ testAssembler [Push (-20), Tru, Tru, Neg]
    putStrLn ""

    putStrLn "Teste 6: "
    print $ testAssembler [Push (-20), Tru, Tru, Neg, Equ]

    putStrLn "Teste 7: "
    print $ testAssembler [Push (-20), Push (-21), Le]
    putStrLn ""

    putStrLn "Teste 8: "
    print $ testAssembler [Push 5, Store "x", Push 1, Fetch "x", Sub, Store "x"]
    putStrLn ""
    -- print $ ("Testando excecoes 1: ")
    -- print $ testAssembler [Push 1, Push 2, And]
    -- print $ ("Testando excecoes 2: ")
    -- print $ testAssembler [Tru, Tru, Store "y", Fetch "x", Tru]

    putStrLn "Teste 9: "
    print $ testAssembler [Push 10,Store "i",Push 1,Store "fact",Loop [Push 1,Fetch "i",Equ,Neg] [Fetch "i",Fetch "fact",Mult,Store "fact",Push 1,Fetch "i",Sub,Store "i"]]
    putStrLn ""






    putStrLn ""

    putStrLn "Test Parser"

    putStrLn "Teste 1: "
    print $ testParser "x := 5; x := x - 1;"
    putStrLn ""

    let (_, stack, state) = run(compile (parse "x := 5; x := x - 1;"), createEmptyStack, createEmptyState)
    putStrLn $ "Stack: " ++ stack2Str stack
    putStrLn $ "State: " ++ state2Str state

    putStrLn "Teste 2: "
    print $ testParser "x := 0 - 2;"
    putStrLn ""

    putStrLn "Teste 3: "
    print $ testParser "if (not True and 2 <= 5 = 3 == 4) then x :=1; else y := 2;"
    putStrLn ""

    putStrLn "Teste 4: "
    print $ testParser "x := 42; if x <= 43 then x := 1; else (x := 33; x := x+1;);"
    putStrLn ""

    putStrLn "Teste 5: "
    print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1;"
    putStrLn ""

    putStrLn "Teste 6: "
    print $ testParser "x := 42; if x <= 43 then x := 1; else x := 33; x := x+1; z := x+x;"
    putStrLn ""

    putStrLn "Teste 7: "
    print $ testParser "x := 44; if x <= 43 then x := 1; else (x := 33; x := x+1;); y := x*2;"
    putStrLn ""

    putStrLn "Teste 8: "
    print $ testParser "x := 42; if x <= 43 then (x := 33; x := x+1;) else x := 1;"
    putStrLn ""

    putStrLn "Teste 9: "
    print $ testParser "if (1 == 0+1 = 2+1 == 3) then x := 1; else x := 2;"
    putStrLn ""

    putStrLn "Teste 10: "
    print $ testParser "if (1 == 0+1 = (2+1 == 4)) then x := 1; else x := 2;"
    putStrLn ""

    putStrLn "Teste 11: "
    print $ testParser "x := 2; y := (x - 3)*(4 + 2*3); z := x +x*(2);"
    putStrLn ""

    putStrLn "Teste 12: "
    print $ testParser "i := 10; fact := 1; while (not(i == 1)) do (fact := fact * i; i := i - 1;);"
    putStrLn ""