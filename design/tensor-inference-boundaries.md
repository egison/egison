# テンソルの設計仕様と実装・検証の対応

[設計仕様](tensor-types.md)は，実引数で具体化した型とクラス制約に基づく推論を定める．[論文](../../type-tensor-paper/ja/main.tex)と [Lean の設計書](../../type-tensor-mech/docs/design.md)はこの規則と例を共有する．

## 1. 実装へ接続する要件

- 全宣言を集めてから定義を一度推論し，型・指数の等式，包含，クラス制約と挿入位置を残す．使用時には一般化した変数を具体化し，値全体を渡せるかを先に調べる．`id` はベクトルを直接受け取り，`pred1 x := x*2-10 == x` は算術を成分ごとに行い，テンソルの等値比較で一つの真偽値を返す．成分型が決まったときはインスタンスの前提まで検査する．
- データのフィールド，関数を受け取る引数，スカラーを要求する構文を区別する．`map inc` はリストの要素に応じて `inc` を一度変換する．`filter` は各要素について一つの真偽値を要求する．パターンで取り出す関数の型を全使用から決める．一回の呼出しでは，別名，格納と取り出し，転送，再帰を通じて同じ関数の型と値，変換と引数列の区切りを保つ．
- 引数を左から順に調べ，丸ごと渡せる引数の渡し方を固定する．部分適用に残る自由な変数は一般化できる．持ち上げを始めたら，同じ引数列の後続のスカラー入力で成分を揃える．関数のテンソルは各適用ごとに引数と軸を揃える．関数の入力では包含の向きを逆にする．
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

## 4. 宣言的な型付け規則と Lean の対応

[引数の順番と部分適用](tensor-types.md#引数の順番と部分適用)の `hc vec inc` は型エラーで，`hcK inc vec` は `[|1,0|]` を返す．[Lean の検査](../../type-tensor-mech/tests/declarative_rules.py)は，部分適用に名前を付けた場合と無名関数の場合も調べる．[部分適用の定理](../../type-tensor-mech/TypeTensor/Conditional/TargetRules.lean) `whole_prefix` は，通常の引数列がまだ続き，現在の入力がスカラーに固定されていないとき，この位置で写像を開始する指数が 0 になることを示す．

再帰版 `myRanks` と `map tensorRank` はともに `[a^p] -> [Integer]` を持つ．リストのテンソルを渡すと，呼出し側でリストごとに適用する．`viaApply` は `a^p -> Bool` である．

```text
def myRanks := rec go -> \xs -> case xs of
  Nil -> Nil
  | Cons x rest -> Cons (tensorRank x) (go rest)
def apply f x := f x
def isScalar x := tensorRank x < 1
def viaApply := apply isScalar

def hRanks x := myRanks [x + 1]
def hApply x := viaApply (x + 1)
hRanks [|1,2|]                    -- [1]
hApply [|1,2|]                    -- False
```

[型付け規則](tensor-typing-rules.md)の `apply konstT` は和を一度捨てて `True` を返す．`tensorRank [x+1]` はリストの階数 0 を返す．

`map inc` と `foldl (+) 0` の型には要素の指数 `p` が残る．リスト全体をたどる条件 `q` は呼出し側で決まる．`t := [|[1],[2,3]|]` なら，`tensorShape (map inc t)` は `[2]`，`sum := foldl (+) 0` に対する `sum t` は `[|1,5|]` となる．[畳み込みと型の共有](tensor-types.md#5-畳み込みと型の共有)に両指数の四通りの組合せを示す．

関数のベクトルと引数の軸を区別する検査には，長さの異なる入力を使える．`tensorShape ([|inc,inc|]_i [|1,2,3|]_j)` は，関数と引数の添字が異なるので `[2,3]` となる．[部分適用と関数のテンソル](tensor-types.md#部分適用と関数のテンソル)に，外微分でこの区別が必要になる例を示す．

Egison 本体の [外微分の例](../sample/math/geometry/exterior-derivative.egi) は `!(flip ∂/∂) params X` と書いて二つの軸を区別する．[Lean の検査](../../type-tensor-mech/tests/declarative_rules.py)では，一次式 `ax+by` を `(a,b)` として，二つの偏微分をそれぞれ組の第一成分と第二成分を取り出す関数で表す．両方の軸を保つと `A = y dx + 3x dy` の外微分の係数は `3 − 1 = 2` となる．Egison 本体には関数と引数の対応する成分を組にし，添字が異なる場合に `tensorShape` にも二軸を反映する実装が必要である．

### 部分適用と高階関数の検査

[Lean の回帰テスト](../../type-tensor-mech/tests/declarative_rules.py)では，次の例の型，値，型エラーを公開入口から検査する．

**クラス制約のある部分適用．** `probe` の二つの実装は同じ関数適用を行う．

```text
class Probe a where
  probe : a -> (a -> Integer) -> Integer
instance Probe Integer where
  probe x k := k x
instance Probe (Integer^1) where
  probe x k := k x
def e x k := probe x k
def v := [|1,-2|]
```

`e v` ではベクトルを丸ごと渡せるので，次の引数には `Integer^1 -> Integer` が必要である．`e v inc` と `let s = e v in s inc` はともに型エラーになる．`tensorRank` を渡すと両方とも `1` を返す．各成分に `inc` を適用する場合は `tensorMap (\x -> e x inc) v` と書くと `[|2,-1|]` を得る．

**関数を渡すときの写像の選択．** `testNot` の条件節はスカラーを要求する．`via` をベクトルに適用すると，その成分を `testNot` に渡せる．

```text
def testNot b := if not b then 1 else 0
def via b := testNot b
def v := [|True,False|]
```

`via : Bool^p -> Integer^p` であり，`via v` は `[|0,1|]` を返す．`map testNot [v]` は `tensorMap testNot` を渡し，`map via [v]` は `p=1` の `via` を渡す．後者では `via` の中で `testNot` を成分ごとに呼ぶ．どちらも `tensorMap` を一か所だけに挿入し，`[[|0,1|]]` を返す．利用者が再帰で定義した `myMap` でも同じである．

**使わない別名と形状．** `hcK` と `vec` は[引数の順番の例](tensor-types.md#引数の順番と部分適用)の定義を使う．

```text
def f x := hcK inc x
tensorShape ([|f,f|] vec)
let unused = f in tensorShape ([|f,f|] vec)
```

`f : Integer^p -> Integer^p` の二つの関数と `vec` の二成分を対応させるので，結果の形状はどちらも `[2]` となる．`tensorShape ([|f,f|]_i [|1,2,3|]_j)` では軸が分かれて `[2,3]` となる．`map f [vec]` と `let unused = f in map f [vec]` はどちらも `[[|1,0|]]` を返す．

### 証明の範囲

**主要型の証明**．[型変数の入力に現れる指数](../../type-tensor-mech/docs/details.md#型変数の入力に現れる指数)について，保存した記録から指数を求める規則との一致と，制約の順序に依存しないことを示した．各データ位置の独立な指数と，それを固定する構文やクラス制約を，式から正しく記録することの証明が残る．式全体について，推論の停止性，宣言的な規則と推論による受理の同値性，推論した型が認められるすべての型を過不足なく表すことを示す．
