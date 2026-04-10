module Calc.Lexer
    ( Token(..)
    , tokenize
    ) where

import Data.Void (Void)
import Data.Text (Text)
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as L

type Lexer = P.Parsec Void Text

data Token
    = TInt Int
    | TPlus
    | TMinus
    | TStar
    | TDiv
    deriving (Show, Eq, Ord)

tokenize :: Text -> Either (P.ParseErrorBundle Text Void) [Token]
tokenize = P.runParser (sc *> P.many tok <* P.eof) "<input>"

sc :: Lexer ()
sc = L.space P.space1 P.empty P.empty

lexeme :: Lexer a -> Lexer a
lexeme = L.lexeme sc

tok :: Lexer Token
tok = P.choice
    [ TInt <$> lexeme number
    , TPlus   <$ lexeme (P.char '+')
    , TMinus  <$ lexeme (P.char '-')
    , TStar   <$ lexeme (P.char '*')
    , TDiv  <$ lexeme (P.char '/')
    ]

number :: Lexer Int
number = lexeme L.decimal
