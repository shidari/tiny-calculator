{-# LANGUAGE FlexibleInstances #-}

module Calc.Parser
    ( Expr(..)
    , BinOp(..)
    , parse
    ) where

import Data.Void (Void)
import Data.List (intercalate)
import Data.List.NonEmpty (toList)
import qualified Text.Megaparsec as P
import Calc.Lexer (Token(..))

data BinOp = Add | Sub | Mul | Div
    deriving (Show, Eq)

data Expr
    = Lit Int
    | Neg Expr
    | BinOp BinOp Expr Expr
    deriving (Show, Eq)

parse :: [Token] -> Either (P.ParseErrorBundle [Token] Void) Expr
parse tokens = P.runParser (expr <* P.eof) "<tokens>" tokens
  where
    -- 足し算・引き算のパーサー: term (('+' | '-') term)*
    expr = do
        first <- term
        rest <- P.many $ do
            op <- (P.satisfy (== TPlus) *> pure Add)
                  P.<|> (P.satisfy (== TMinus) *> pure Sub)
            t <- term
            pure (op, t)
        pure (foldl' (\acc (op, t) -> BinOp op acc t) first rest)

    -- 掛け算・割り算のパーサー: number (('*' | '/') number)*
    term = do
        first <- number
        rest <- P.many $ do
            op <- (P.satisfy (== TStar) *> pure Mul)
                  P.<|> (P.satisfy (== TDiv) *> pure Div)
            n <- number
            pure (op, n)
        pure (foldl' (\acc (op, n) -> BinOp op acc n) first rest)

    -- 数値リテラル or 単項マイナスのパーサー
    number =
        (P.satisfy (== TMinus) *> (Neg <$> number))
        P.<|> do
            t <- P.satisfy (\t -> case t of TInt _ -> True; _ -> False)
            case t of
                TInt n -> pure (Lit n)
                _      -> fail "expected number"

-- エラーメッセージ表示用のインスタンス
instance P.VisualStream [Token] where
    showTokens _ = intercalate " " . map showTok . toList
      where
        showTok (TInt n) = show n
        showTok TPlus    = "+"
        showTok TMinus   = "-"
        showTok TStar    = "*"
        showTok TDiv     = "/"

instance P.TraversableStream [Token] where
    reachOffset o ps = (Nothing, ps { P.pstateOffset = max o (P.pstateOffset ps) })
