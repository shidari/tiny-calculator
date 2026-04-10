module Calc.Interpreter
    ( interpret
    ) where

import qualified Data.Text as T
import Calc.Lexer (tokenize)
import Calc.Parser (Expr(..), BinOp(..), parse)

-- | テキストを受け取り、字句解析→構文解析→評価を行い結果を文字列で返す
interpret :: T.Text -> String
interpret input =
    case tokenize input of
        Left err -> "Lexer error: " ++ show err
        Right tokens ->
            case parse tokens of
                Left err -> "Parse error: " ++ show err
                Right ast -> show (eval ast)
  where
    eval e = case e of
        Lit n          -> n
        Neg x          -> negate (eval x)
        BinOp Add l r  -> eval l + eval r
        BinOp Sub l r  -> eval l - eval r
        BinOp Mul l r  -> eval l * eval r
        BinOp Div l r  -> eval l `div` eval r
