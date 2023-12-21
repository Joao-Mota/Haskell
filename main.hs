data Inst =
  Push Integer | Add | Mult | Sub | Tru | Fals | Equ | Le | And | Neg | Fetch String | Store String | Noop |
  Branch Code Code | Loop Code Code
  deriving Show

type Code = [Inst]



-- Stack definition
data Types = IntV Integer | BoolV Bool
    deriving Show
        
data StackList a = Stk [a]

type Stack = StackList Types



-- State definition
type State = [(String, Types)]



-- Arithmetic and Boolean expressions

add :: Stack -> Stack
add (Stk (IntV x : IntV y : xs)) = Stk (IntV(x + y):xs)
add (Stk (BoolV _ : _ : _)) = error "Stack.add: attempting to add Booleans"
add _ = error "Stack.add: empty stack"

sub :: Stack -> Stack
sub (Stk (IntV x : IntV y : xs)) = Stk (IntV(x - y):xs)
sub (Stk (BoolV _ : _ : _)) = error "Stack.add: attempting to subtract Booleans"
sub _ = error "Stack.sub: empty stack"

mult :: Stack -> Stack
mult (Stk (IntV x : IntV y : xs)) = Stk (IntV(x * y):xs)
mult (Stk (BoolV _ : _ : _)) = error "Stack.add: attempting to multiply Booleans"
mult _ = error "Stack.mult: empty stack"

eq :: Stack -> Stack
eq (Stk (IntV x : IntV y : xs)) = Stk (BoolV(x == y):xs)
eq (Stk (BoolV x : BoolV y : xs)) = Stk (BoolV(x == y):xs)
eq (Stk (BoolV _ : _ : _)) = error "Stack.eq: attempting to compare Booleans"
eq _ = error "Stack.eq: empty stack"

le :: Stack -> Stack
le (Stk (IntV x : IntV y : xs)) = Stk (BoolV(x <= y):xs)
le (Stk (BoolV _ : _ : _)) = error "Stack.le: attempting to compare Booleans"
le _ = error "Stack.le: empty stack"

push :: Types -> Stack -> Stack
push x (Stk xs) = Stk (x:xs)







stack2Str :: Stack -> String
stack2Str (Stk []) = ""
stack2Str (Stk [x]) = case x of
    IntV a -> show a
    BoolV a -> show a
stack2Str (Stk (x:xs)) = case x of
    IntV a -> show a ++ "," ++ stack2Str (Stk xs)
    BoolV a -> show a ++ "," ++ stack2Str (Stk xs)

createEmptyStack :: Stack 
createEmptyStack = Stk []

createEmptyState :: State
createEmptyState = []

-- fst and snd return the first and second element of a tuple, respectively
state2Str :: State -> String
state2Str [] = ""
state2Str [x] = fst x ++ "=" ++ show (snd x)
state2Str (x:xs) = fst x ++ "=" ++ show (snd x) ++ "," ++ state2Str xs

fetch :: String -> Stack -> State -> Stack
fetch variable stack (x:xs) | variable == fst x = push (snd x) stack
                            | otherwise = fetch variable stack xs
fetch variable stack [] = error "Variable not found"

store :: String -> Stack -> State -> State
store variable stack (x:xs) | variable == fst x = (variable, head (getStack stack)) : xs 
                            | otherwise = x : store variable stack xs
store variable stack [] = [(variable, head (getStack stack))]

getStack :: Stack -> [Types]
getStack (Stk xs) = xs


-- test stack
s1 = push (IntV 9) (push (IntV 3) (push (IntV 3) createEmptyStack))

-- test state
s2 = [("x", IntV 0), ("y", BoolV True)]



-- Write an interpreter for programs in the same machine, which given a list of in-structions (type defined as Code, i.e. type Code = [Inst]),
-- a stack (type defined as Stack) and that is initially empty, and a storage (type defined as State), runs the list of instructions
-- returning as ouput an empty code list, a stack and the output values in the storage.
--run :: (Code, Stack, State) -> (Code, Stack, State)
