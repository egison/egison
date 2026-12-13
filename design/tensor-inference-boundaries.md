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

[宣言的な型付け規則](tensor-typing-rules.md)は，型推論の手続きを参照せずに，式に認める型と挿入を定める．2026-12-13 に，同書 §9 の三つの場合を，利用者の定義を組み込みの関数と同じに扱う形で確定した．Lean の推論器（type-tensor-mech `584ef6a7`）は，この三つの場合を規則どおりに扱う．同書 §9 の例と，その書き換え（部分適用の十通りの書き方など）は，type-tensor-mech の `tests/declarative_rules.py` で検査する．

残る相違は，型スキームが型変数の入力に指数を明記しない二つの場合である．規則 §6 は，全体として使うフィールドと，全体として使う位置に渡した型変数の型の値に指数を明記する．推論器は次の定義で指数を表示しない．呼び出す側は表示された型に従うので，計算結果を渡したときの結果が，式を直接書いた場合と異なる．各項目は，推論器を規則に合わせて検査に例を加えた時点で削除する．以下の「現在」は推論器の動作である．

**利用者の定義が型変数のフィールドを全体として使う場合**．組み込みの `map` を使う定義では指数が表示され，同じ計算を再帰とパターンで書いた定義では表示されない．

```text
def ranks xs := map tensorRank xs          -- [a^p] -> [Integer]
def myRanks xs := case xs of
  []        -> []
  x :: rest -> tensorRank x :: myRanks rest
myRanks                                    -- 規則: [a^p] -> [Integer]          現在: [a] -> [Integer]
def h x := myRanks [x + 1]                 -- 規則: Integer^p -> [Integer]      現在: Integer -> [Integer]
h [|1,2|]                                  -- 規則: [1]                         現在: [|[0],[0]|]
myRanks [[|1,2|] + 1]                      -- [1]（式を直接書いた場合）
```

データ型のフィールドでも同じである．`boxRank b := case b of Box u -> tensorRank u` は `Box a -> Integer`，`fstRank p := case p of Pair u w -> tensorRank u` は `Pair a b -> Integer` と表示される．`def h x := boxRank (Box (x + 1))` に `[|1,2|]` を渡すと，規則では `1`，現在は `[|0,0|]` になる．成分型が決まるフィールド（`mapInc` の `[Integer^p]`，`unboxInc` の `Box Integer^p`）では指数が表示され，この相違はない．

**`apply f x := f x` に関数を渡して得た定義**．渡した関数の入力の指数が，結果の型に表示されない．引数を明記して `def viaApply x := apply isScalar x` と書いても同じである．定義の中で `apply isScalar (x + 1)` と直接書いた場合は規則どおりに扱う．

```text
def isScalar x := tensorRank x < 1         -- a^p -> Bool
def viaApply := apply isScalar             -- 規則: a^p -> Bool                 現在: a -> Bool
def h x := viaApply (x + 1)                -- 規則: Integer^p -> Bool           現在: Integer -> Bool
h [|1,2|]                                  -- 規則: False                       現在: [|True,True|]
apply isScalar ([|1,2|] + 1)               -- False（式を直接書いた場合）
```

どちらの場合も，全体として使うという情報は，保存した型そのものではなく，型の等式と変換位置の側にだけ残る．型の表示は，型変数に指数を書くかどうかを保存した型に書かれた指数から決めるので，この二つの場合に指数が表示されない．

**主要型の証明**．推論が停止すること，推論が成功するのは規則が型を認める場合に限ること，推論した型スキームが主要であることを，宣言的な型付け規則に対して示す．規則の W1〜W4 のほかに推論が入力に指数を残す理由がないことも，この証明で確かめる．

