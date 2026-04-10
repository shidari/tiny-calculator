# tiny-calculator

Megaparsecで作った学習用の整数電卓。Lexer / Parser / Interpreter の3層構成。

## 対応する演算

- 四則演算: `+` `-` `*` `/`（整数除算）
- 単項マイナス: `-42`
- 優先順位: `*` `/` は `+` `-` より先に計算される

## ビルド・実行

```
stack build
stack exec tiny-calculator-exe
```

```
tiny-calculator (type an expression, Ctrl-D to quit)
> 2 + 3 * 4
14
> 10 / 3
3
> -5 + 3
-2
```

## テスト

```
stack test
```
