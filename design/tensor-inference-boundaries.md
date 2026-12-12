# テンソルの設計仕様と実装・検証の対応

[設計仕様](tensor-types.md)は，実引数で具体化した型とクラス制約に基づく推論を定める．[論文](../../type-tensor-paper/ja/main.tex)と [Lean の設計書](../../type-tensor-mech/docs/design.md)はこの規則と例を共有する．

## 1. 実装へ接続する要件

- 全宣言を集めてから定義を一度推論し，型・指数の等式，包含，クラス制約と挿入位置を残す．使用時には一般化した変数を具体化し，値全体を渡せるかを先に調べる．`id` はベクトルを直接受け取り，`pred1 x := x*2-10 == x` は算術を成分ごとに行い，テンソルの等値比較で一つの真偽値を返す．成分型が決まったときはインスタンスの前提まで検査する．
- データのフィールド，関数を受け取る引数，スカラーを要求する構文を区別する．`map inc` はリストの要素に応じて `inc` を一度変換する．`filter` は各要素について一つの真偽値を要求する．パターンで取り出す関数の型を全使用から決める．一回の呼出しでは，別名，格納と取り出し，転送，再帰を通じて同じ関数の型と値，変換と引数列の区切りを保つ．
- 部分適用では，同じ引数列の後続のスカラー入力で成分を揃える．関数のテンソルは各適用ごとに引数と軸を揃える．関数の入力では包含の向きを逆にする．
- 見出し・ラムダ式の仮引数・式の型注釈は推論後に検査する．入力の指数とクラス制約が許す全組合せを保つ．返り値の階数0の表明は，各呼出しの結果を組み立てる前に検査する．

## 2. 記法と評価

論文の例は提案するコア言語の記法を用いる．階数を返す `tensorRank` は Egison の `tensorOrder` に対応する．Egison 本体では型付きの定義に結果型を書き，クラスの宣言では引数ごとに型を書く．コア言語のラムダ式で仮引数に書く型は，定義の見出しと同じく，推論結果に対する注釈である．

コア言語の値呼びは関数に渡す前に引数を評価し，独立の束縛の右辺も評価する．Egison 本体は必要になった時点で値を求める．形状が不正な `let z := tensor [2] [1] in 3` で，コア言語は形状エラーを返し，本体は `3` を返す．

Egison の変更先は [FILE_MAPPING.md](FILE_MAPPING.md)，処理の流れは [implementation.md](implementation.md) にある．[実行結果の比較](../../type-tensor-mech/docs/implementation-audit.md#egison-本体との照合)に高階関数，部分適用，辞書，形状，型注釈の相違を示す．[証明の対応](../../type-tensor-mech/docs/details.md)と[残る課題](../../type-tensor-mech/docs/open-problems.md)は個々の検査と一般定理を区別する．

## 3. 検査対象

型・挿入位置・値・エラーを照合する．

| 検査対象 | 既存の検査 |
| --- | --- |
| 型・クラス制約・挿入，受け取り側との型の整合 | `test/TensorInference.hs` |
| 高階関数，部分適用，別名，捕捉，再帰 | `test/lib/core/tensor-higher-order.egi`，`tensor-function-families.egi` |
| リストと分岐の共通型，階数 0 の包含 | `test/lib/core/tensor-result-types.egi`，`tensor-result-admission.egi` |
| 積，テンソル型の位置からの入力の決定 | `test/lib/core/tensor-demand.egi`，`indexed-definition-constraints.egi` |
| 形状と添字，生成関数が返すテンソルの組立て | `test/lib/math/tensor.egi`，`tensor-assembly.egi` |
| 名前のない軸と添字の有効範囲，微分形式 | `test/lib/math/symbol-scopes.egi`，`mini-test/9921-appended-index-prefix.egi` |
| Lean の規則の検査 | `type-tensor-mech/tests/algebraic.py`，`tensor_demand.py`，`specification_alignment.py`，`class_declarations.py`，`annotation_specialization.py`，`returned_parameters.py`，`function_groups.py` |
| テンソル公開操作の正常結果とエラー | `type-tensor-mech/tests/egison-tensor-operations.json` |

特に `discard inc` と `map inc` の部分適用，`gp` の複数使用，`mapFlip` の引数順，`observe` の関数の形状，`sum2`，`twiceSum`，`mysum`，入れ子の `map`，再帰的な `mapInc`，捨てる計算を含む `ignore` を検査する．形状エラーを回避するために挿入位置を変えてはならない．

共通型は `commonResultType`・`commonCollectionType`，組立ては `Core.normalizeTensorWHNF`，追加添字は `refTensorWithOverride`，内部の空の配列への参照は `emptyReference` が検査対象となる．実装後に回帰検査，数式処理の警告・エラー・実行時間，Lean の全検査と公理監査を行う．

## 4. 宣言的な型付け規則に合わせる作業

[宣言的な型付け規則](tensor-typing-rules.md)は，型推論の手続きを参照せずに，式に認める型と挿入を定める．2026-12-13 に，同書 §9 の三つの場合を，利用者の定義を組み込みの関数と同じに扱う形で確定した．Lean の推論器（type-tensor-mech `bc01dea2`）の動作は，この三つの場合に規則と異なる．各項目は，推論器を規則に合わせて検査に例を加えた時点で削除する．以下の「現在」は推論器の動作である．

**指数を明記した入力に計算結果を渡す場合**（規則 §9.1）．指数が受け取った関数の型の書き方やフィールドの持ち上げに由来すると，計算を持ち上げて全体を渡す代わりに，呼び出す側の定義全体を持ち上げる．

```text
def composed := compose tensorRank inc     -- Integer^p -> Integer
def h2 x := composed (x + 1)               -- 規則: Integer^p -> Integer        現在: Integer -> Integer
h2 [|1,2|]                                 -- 規則: 1                           現在: [|0,0|]
def h4 x := mapInc [x + 1]                 -- 規則: Integer^p -> [Integer^p]    現在: Integer -> [Integer]
h4 [|1,2|]                                 -- 規則: [[|3,4|]]                   現在: [|[3],[4]|]
```

同じ違いが次の式にもある．`apply tensorRank (x + 1)`，`step inc (x + 1)`，`discard inc (x + 1)`，`def d := discard inc` に対する `d (x + 1)`，`map`・`foldl` と同じ型を持つ再帰的な定義に渡す `[x + 1]`．また `def viaApply := apply isScalar` は `a -> Bool` と表示され，`isScalar` の `a^p` が残らない．フィールドを `tensorRank` に渡す `fstRank p := case p of Pair u w -> tensorRank u` も `Pair a b -> Integer` と表示され，フィールドの指数が明記されない．

**利用者の定義した関数の部分適用**（規則 §9.2）．`foldl` と同じ型を持つ再帰的な定義 `myFold` に対する `def sumB := myFold (+) 0`，および `def addTo acc xs := foldl (+) acc xs` に対する `def sum := addTo 0` は，使用ごとに具体化されない．

```text
(if sumB [1,2] < 5 then 1 else 0, sumB [[|1,2|]])   -- 規則: (1,[|1,2|])   現在: 型エラー
```

**結果が一つの値に決まる受け取った関数に値を渡す場合**（規則 §9.3）．その場で適用するラムダ式の仮引数は規則どおりに扱われ，定義の仮引数はスカラーになる．

```text
def g13 k x := if k 0 then k (x + 1) else False
g13 : 規則: (Integer^p -> Bool) -> Integer^p -> Bool    現在: (Integer -> Bool) -> Integer -> Bool
g13 isScalar [|0,5|]     -- 規則: False   現在: [|True,True|]
def hc x k := if k (x + 1) > 0 then 1 else 0
hc [|1,-2|] (\t -> length (tensorShape t))   -- 規則: 1   現在: [|0,0|]
```

`def gdirect k x := if k x then x + 1 else x` のように，受け取った関数に仮引数をそのまま渡し，別の位置でその仮引数に算術を使う定義も，現在はスカラーの入力になる．

**主要型の証明**．推論が停止すること，推論が成功するのは規則が型を認める場合に限ること，推論した型スキームが主要であることを，宣言的な型付け規則に対して示す．規則の W1〜W4 のほかに推論が入力に指数を残す理由がないことも，この証明で確かめる．

