import Text.Parsec
import Text.Parsec.String (Parser)

-- Define a parser for a single integer
integer :: Parser Integer
integer = read <$> many1 digit

-- Define a parser for a comma-separated list of integers
intList :: Parser [Integer]
intList = integer `sepBy` char ','

-- Example usage
main :: IO ()
main = do
  let input = "1,2,3,4,5"
  case parse intList "" input of
    Left err -> putStrLn $ "Parse error: " ++ show err
    Right result -> putStrLn $ "Parsed result: " ++ show result
