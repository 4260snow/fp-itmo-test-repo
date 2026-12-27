module Part7.Lang where
-- import Util (notImplementedYet)
import Control.Applicative (many, (<|>))
import Part7.Parser

data Command = MoveRight | MoveLeft | Inc | Dec | Output | Input | Loop [Command]
  deriving (Show, Eq)

data Lang = Program [Command] deriving (Show, Eq)

command :: Parser Command
command =
      (charP '>' *> pure MoveRight)
  <|> (charP '<' *> pure MoveLeft)
  <|> (charP '+' *> pure Inc)
  <|> (charP '-' *> pure Dec)
  <|> (charP '.' *> pure Output)
  <|> (charP ',' *> pure Input)
  <|> loop

loop :: Parser Command
loop = do
  charP '['
  xs <- many command
  charP ']'
  return (Loop xs)

parse :: String -> Either String Lang
parse s = do
  let code = filter (`elem` "><+-.,[]") s
  (_, xs) <- runParser (many command <* eofP) code
  return (Program xs)
