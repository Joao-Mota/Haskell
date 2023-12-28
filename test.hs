import Data.List (intercalate, sortBy)
import Text.Parsec ((<|>), char, digit, lower, many1, spaces, string, between, try, eof, letter, chainl1, endBy1)
import Text.Parsec.String (Parser)
import qualified Text.Parsec as P
import Debug.Trace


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
    BoolV True : xs -> run (c1 ++ rest, xs, state)
    BoolV False : xs -> run (c2 ++ rest, xs, state)
    _ -> error "Run-time error"

loop :: Code -> Code -> Stack -> State -> Code -> (Code, Stack, State)
loop c1 c2 stack state rest =
  run (c1 ++ [Branch c2 [Loop c1 c2], Noop] ++ rest, stack, state)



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
    Branch c1 c2 -> run (c1, stack, state)
    Loop c1 c2 -> run (c1 ++ [Branch c1 c2, Noop] ++ xs, stack, state)






-- To help you test your assembler
testAssembler :: Code -> (String, String)
testAssembler code = (stack2Str stack, state2Str state)
    where (_,stack,state) = run(code, createEmptyStack, createEmptyState)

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



-- Part 2


-- Arithmetic expressions
data Aexp = Var String | Num Integer | AddB Aexp Aexp | SubB Aexp Aexp | MultB Aexp Aexp
    deriving Show

-- Boolean expressions
data Bexp = TrueB | FalseB | EqualA Aexp Aexp | NotEqualA Aexp Aexp | EqualB Bexp Bexp | NotEqualB Bexp Bexp | LessThan Aexp Aexp | GreaterThan Aexp Aexp | AndB Bexp Bexp | NotB Bexp | LessThanB Bexp Bexp | GreaterThanB Bexp Bexp
    deriving Show

-- Statements
data Stm = Assign String Aexp | Sequence Stm Stm | If Bexp Stm Stm | While Bexp Stm
    deriving Show


compile :: [Stm] -> Code
compile [] = []
compile (x:xs) = case x of
    Assign var aexp -> compA aexp ++ [Store var] ++ compile xs
    Sequence stm1 stm2 -> compile [stm1] ++ compile [stm2] ++ compile xs
    If bexp stm1 stm2 -> compB bexp ++ [Branch (compile [stm1]) (compile [stm2])] ++ compile xs
    While bexp body -> [Loop (compB bexp) (compile [body])] ++ compile xs

compA :: Aexp -> Code
compA (Var var) = [Fetch var]
compA (Num n) = [Push n]
compA (AddB a1 a2) = compA a1 ++ compA a2 ++ [Add]
compA (SubB a1 a2) = compA a2 ++ compA a1 ++ [Sub]
compA (MultB a1 a2) = compA a1 ++ compA a2 ++ [Mult]

compB :: Bexp -> Code
compB TrueB = [Tru]
compB FalseB = [Fals]
compB (EqualA a1 a2) = compA a1 ++ compA a2 ++ [Equ]
compB (NotEqualA a1 a2) = compA a1 ++ compA a2 ++ [Equ, Neg]
compB (EqualB b1 b2) = compB b1 ++ compB b2 ++ [Equ]
compB (NotEqualB b1 b2) = compB b1 ++ compB b2 ++ [Equ, Neg]
compB (LessThan a1 a2) = compA a1 ++ compA a2 ++ [Le]
compB (GreaterThan a1 a2) = compA a1 ++ compA a2 ++ [Le, Neg]
compB (AndB b1 b2) = compB b1 ++ compB b2 ++ [And]
compB (NotB b) = compB b ++ [Neg]
compB (LessThanB b1 b2) = compB b1 ++ compB b2 ++ [Le]
compB (GreaterThanB b1 b2) = compB b1 ++ compB b2 ++ [Le, Neg]




-- Parser for integer literals
integer :: Parser Integer
integer = read <$> many1 digit

-- Parser for variable names
variable :: Parser String
variable = many1 letter

-- Helper function for parsing expressions inside parentheses
parens :: Parser Aexp
parens = char '(' *> spaces *> aexp <* spaces <* char ')'

-- Parser for arithmetic expressions
aexp :: Parser Aexp
aexp = chainl1 term op

-- Parser for terms
term :: Parser Aexp
term = chainl1 factor op

-- Parser for factors
factor :: Parser Aexp
factor = parens <|> atom

-- Parser for atoms
atom :: Parser Aexp
atom = try (Var <$> variable) <|> (Num <$> integer)

-- Parser for addition and subtraction operations
op :: Parser (Aexp -> Aexp -> Aexp)
op = do
  spaces
  op <- (char '+' *> return AddB) <|> (char '-' *> return SubB) <|> (char '*' *> return MultB)
  spaces
  return op

-- Parse a string into an arithmetic expression
parseAexp :: String -> Either P.ParseError Aexp
parseAexp = P.parse (spaces *> aexp <* spaces <* eof) ""
-- parseAexp "2 + (3 * 4)"


bexp :: Parser Bexp
bexp = chainl1 termB opB

opB :: Parser (Bexp -> Bexp -> Bexp)
opB = do
  spaces
  op <- (string "&&" *> return AndB)
        <|> (string "==" *> return EqualB)
        <|> (string "!=" *> return NotEqualB)
        <|> (string "<=" *> return LessThanB)
        <|> (string ">=" *> return GreaterThanB)
  spaces
  return op


termB :: Parser Bexp
termB = chainl1 factorB (spaces >> return AndB)


factorB :: Parser Bexp
factorB = parensB <|> atomB

parensB :: Parser Bexp
parensB = char '(' *> spaces *> bexp <* spaces <* char ')'


atomB :: Parser Bexp
atomB =
  try (TrueB <$ string "True") <|>
  try (FalseB <$ string "False") <|>
  try equalB <|>
  try notEqualB <|>
  try lessThanB <|>
  try greaterThanB <|>
  try andB <|>
  try (NotB <$ string "not" <*> bexp)


-- Parser for NOT expressions
notBexp :: Parser Bexp
notBexp = do
  string "not"
  spaces
  expr <- bexp
  case expr of
    TrueB -> return $ NotB FalseB
    FalseB -> return $ NotB TrueB
    _ -> fail "Expected a boolean expression after 'not'"


-- Parser for True boolean constant
trueB :: Parser Bexp
trueB = string "True" *> return TrueB

-- Parser for False boolean constant
falseB :: Parser Bexp
falseB = string "False" *> return FalseB


equalB :: Parser Bexp
equalB = do
  a1 <- aexp
  spaces
  string "=="
  spaces
  EqualA a1 <$> aexp

notEqualB :: Parser Bexp
notEqualB = do
  a1 <- aexp
  spaces
  string "!="
  spaces
  NotEqualA a1 <$> aexp

lessThanB :: Parser Bexp
lessThanB = do
  a1 <- aexp
  spaces
  string "<"
  spaces
  LessThan a1 <$> aexp

greaterThanB :: Parser Bexp
greaterThanB = do
  a1 <- aexp
  spaces
  string ">"
  spaces
  GreaterThan a1 <$> aexp

andB :: Parser Bexp
andB = do
  b1 <- bexp
  spaces
  string "&&"
  spaces
  AndB b1 <$> bexp


-- Modified parser for statements
stm :: Parser [Stm]
stm = endBy1 singleStm (char ';' *> spaces)

-- Parser for a single statement
singleStm :: Parser Stm
singleStm = try assignStm <|> try ifStm <|> try whileStm

-- Parser for assignments
assignStm :: Parser Stm
assignStm = do
  trace "entrou assignStm" $ return ()
  var <- variable
  spaces
  string ":="
  spaces
  Assign var <$> aexp

ifStm :: Parser Stm
ifStm = do
  trace "entrou if" $ return ()
  string "if"
  spaces
  cond <- bexp
  trace ("Condition: " ++ show cond) $ return ()  -- Print the condition
  spaces
  string "then"
  spaces
  stm1 <- singleStm
  trace ("Then branch: " ++ show stm1) $ return ()  -- Print the then branch
  spaces
  string "else"
  spaces
  elseBranch <- singleStm
  trace ("Else branch: " ++ show elseBranch) $ return ()  -- Print the else branch
  return $ If cond stm1 elseBranch





-- Parser for while statements
whileStm :: Parser Stm
whileStm = do
  string "while"
  spaces
  bexp <- bexp
  spaces
  string "do"
  spaces
  While bexp <$> singleStm


-- Parse a string into statements
parse :: String -> [Stm]
parse input = case P.parse (spaces *> stm <* eof) "" input of
  Left err -> error $ "Parse error: " ++ show err
  Right result -> result


-- To help you test your parser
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
