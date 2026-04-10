module Main (main) where

import qualified Data.Text as T
import Test.QuickCheck
import Calc.Interpreter (interpret)

main :: IO ()
main = do
    putStrLn "=== tiny-calculator tests ==="

    putStrLn "prop: 整数リテラルはそのまま返る"
    quickCheck propLiteral

    putStrLn "prop: a + b == a + b"
    quickCheck propAdd

    putStrLn "prop: a - b == a - b"
    quickCheck propSub

    putStrLn "prop: a * b == a * b"
    quickCheck propMul

    putStrLn "prop: a `div` b == a `div` b (b /= 0)"
    quickCheck propDiv

    putStrLn "prop: 掛け算は足し算より優先"
    quickCheck propPrecedence

    putStrLn "prop: 単項マイナス"
    quickCheck propNeg

-- 整数リテラルはそのまま返る
propLiteral :: Int -> Bool
propLiteral n =
    interpret (T.pack (show n)) == show n

-- 足し算
propAdd :: Int -> Int -> Bool
propAdd a b =
    interpret (T.pack (show a ++ " + " ++ show b)) == show (a + b)

-- 引き算
propSub :: Int -> Int -> Bool
propSub a b =
    interpret (T.pack (show a ++ " - " ++ show b)) == show (a - b)

-- 掛け算
propMul :: Int -> Int -> Bool
propMul a b =
    interpret (T.pack (show a ++ " * " ++ show b)) == show (a * b)

-- 割り算 (0除算を除く)
propDiv :: Int -> NonZero Int -> Bool
propDiv a (NonZero b) =
    interpret (T.pack (show a ++ " / " ++ show b)) == show (a `div` b)

-- 優先順位: a + b * c == a + (b * c)
propPrecedence :: Int -> Int -> Int -> Bool
propPrecedence a b c =
    interpret (T.pack (show a ++ " + " ++ show b ++ " * " ++ show c))
    == show (a + b * c)

-- 単項マイナス
propNeg :: Int -> Bool
propNeg n =
    interpret (T.pack ("-" ++ show n)) == show (negate n)
