# テンソル型と適用時の持ち上げ

本書は型推論と自動挿入の設計仕様である．例には[論文](../../type-tensor-paper/ja/main.tex)と同じ記法を使う．角括弧はリスト，`[|…|]` はテンソルを表す．[実装との対応](tensor-inference-boundaries.md)に Egison 本体での表記と検査箇所，[Lean の設計書](../../type-tensor-mech/docs/design.md)に推論・生成・実行の規則を示す．[宣言的な型付け規則](tensor-typing-rules.md)は，本書の規則を，型推論の手続きを参照しない形で述べる．

## 1. 型の記法

テンソルの軸の本数を階数，軸長の列を形状と呼ぶ．スカラーの形状は `[]` である．条件付きテンソル型 `T^p` は，指数が 0 なら `T`，1 なら `T` の成分を持つ任意の階数のテンソルを表す．階数0の包含により `T` の値を式も値も変えずに `T^1` として渡せる．関数の入力では包含の向きが逆になる．例えば `Integer^1 -> Bool` は整数も受け取れる．

指数には 0，1，変数，論理和・論理積・否定を使う．同じ変数の出現は同じ選択を共有し，`(T^p)^q = T^(p∨q)` とする．`[a^p]` の指数は要素，`[a]^p` の指数はリスト全体に付く．型変数 `a` は外側の指数が 0 の型を表し，`a^0` と同じ意味を持つ．例えば `Integer` と `[Integer^1]` はどちらも `a` に代入できる．整数ベクトルは `a^p` で `a = Integer`，`p = 1` と表す．

### 関数型の引数列

定義の推論で結果側に連続して現れる矢印を一つの引数列とする．`def add x := \y -> x+y` と `def add x y := x+y` はどちらも二引数である．入力内の矢印は数えない．結果の型変数を後で関数型に具体化した場合，その関数は別の引数列を持つ．この区切りを `A -> (B -> C)` と書く．部分適用で持ち上げを続けるのは同じ引数列の中だけである．

```text
def inc x := x + 1
def keep b x := if b then x else x
def run b f n := if b then f n else f n
def v := [|True,False|]
tensorShape (keep v inc)   -- [2]
tensorShape (run v inc)    -- []
keep v inc 4               -- [|5,5|]
run v inc 4                -- [|5,5|]
```

`keep` の結果型は第二引数と同じ型変数である．ここでは二回の呼出しがそれぞれ関数を返す．`run` は第三引数を待つ一つの関数を返す．型注釈，分岐，要素の型の照合，関数の受け渡しでも，推論した区切りを保つ．

## 2. 基本の型

波括弧には呼出し側で満たすべきクラス制約を書く．型クラスは型に対する操作を宣言し，インスタンスがその実装を与える．

```text
(+)         : {AddSemigroup a} a -> a -> a
(*)         : {MulSemigroup a} a -> a -> a
(-)         : {AddGroup a} a -> a -> a
min, max    : {Ord a} a -> a -> a
(<), (>)    : {Ord a} a -> a -> Bool
minAndMax   : {Ord a} a^p -> a^q -> (a^(p∨q), a^(p∨q))
inc         : Integer^p -> Integer^p
ignore      : Integer^p -> Bool
tensorShape : a^p -> [Integer]
tensorRank  : a^p -> Integer
tensorCells : a^p -> [a]
tensorMap   : (a -> b^q) -> a^p -> b^(p∨q)
tensorMap2  : (a -> b -> c^r) -> a^p -> b^q -> c^(p∨q∨r)
tensorIndices : a^p -> [TensorIndex]
dfOrder     : a^p -> Integer
sameIndexedShape, sameTensorLayout : a^p -> a^q -> Bool
flipIndices : a^p -> a^p
transpose   : [Symbol] -> a^p -> a^p
subrefs, suprefs, subrefs!, suprefs! : a^p -> [b^q] -> a^p
contract    : a^p -> [a^p]
contractWith : (a^p -> a^p -> a^p) -> a^p -> a^p
generateTensor : ([Integer] -> a^p) -> [Integer] -> a^1
id          : a^p -> a^p
map         : (a^p -> b^q) -> [a^p] -> [b^q]
filter      : (a^p -> Bool) -> [a^p] -> [a^p]
zip         : [a^p] -> [b^q] -> [(a^p, b^q)]
mapInc      : [Integer^p] -> [Integer^p]
foldl       : (b^p -> a^q -> b^p) -> b^p -> [a^q] -> b^p
foldl (+) 0 : [Integer^p] -> Integer^p
discard     : (a^p -> b^q) -> a^p -> Bool
length      : [a^p] -> Integer
(==)        : {Eq a^p} a^p -> a^p -> Bool
pred1       : Integer^p -> Bool
gp          : (Integer^p -> b^q) -> [Integer^p]^r -> ([b^q]^r, b^q)
twin        : (Integer^1 -> b^q) -> (b^q, b^q)
```

## 3. 適用と関数の受け渡し

全クラス・インスタンス宣言を先に集める．実引数を左から順に調べ，その時点までに同じ型変数にかかる制約を合わせて関数型を具体化する．そのまま渡せる値は全体を一度渡す．スカラー入力にテンソルを渡す必要があれば，成分型で制約を解いて関数を成分ごとに適用する．これを持ち上げと呼ぶ．`tensorMap` は一引数の成分ごとの適用，`tensorMap2` は二引数の対応する成分への適用を表す．スカラーは全成分で共有する．

```text
id [|1,2|]   -- [|1,2|]
[|1,2|] + 10 -- [|11,12|]
inc [|1,2|]
  -> tensorMap2 (+) [|1,2|] 1

map inc [[|1,2|]]
  -> map (\t -> tensorMap2 (+) t 1) [[|1,2|]]
  -- [[|2,3|]] : [Integer^1]
```

最初の例では `a = Integer`，`p = 1` とすればよい．加算には整数テンソルのインスタンスがないので整数の加算を使う．最後の例ではリストの要素型が `Integer^1` である．`inc` は指数を 1 に具体化して渡す．成分をたどるのは `inc` の本体の加算である．関数やリストのテンソルが `map` 自身の入力に来たときは，`map` 全体を持ち上げる．

```text
map [|inc, inc|] [1,2]
  -> tensorMap (\k -> map k [1,2]) [|inc, inc|]
  -- [|[2,3],[2,3]|] : [Integer]^1

map inc [|[1,2],[3,4]|]
  -> tensorMap (\xs -> map inc xs) [|[1,2],[3,4]|]
  -- [|[2,3],[4,5]|] : [Integer]^1
```

両方がテンソルなら，別々の写像で添字の関係を失わず，`tensorMap2 (\k xs -> map k xs) ks xss` のように扱う．通常の `map inc` が返す `[Integer^1]` と，この `[Integer]^1` は異なる．

`discard` の第二引数は，受け取った関数の入力と同じ型を持つ．

```text
discard k x := let unused = k x in True

discard inc [|1,2|]
  -> discard (\t -> tensorMap (\x -> x + 1) t) [|1,2|]
  -- True : Bool

discard [|inc, inc|] 1
  -> tensorMap (\k -> discard k 1) [|inc, inc|]
  -- [|True,True|] : Bool^1
```

一つ目は `inc` の指数を 1 に具体化すればよい．二つ目は関数のベクトルに対して `discard` を二回呼ぶ．`count k xs := length (map k xs)` の型も同じ理由で `(a^p -> b^q) -> [a^p]^r -> Integer^r` になる．

## 4. クラス制約と定義の中の適用

### 等値比較とインスタンスの選択

`instance {Eq a^0} Eq (a^1)` はテンソルの成分型について等値比較を要求する．`a^0` は，頭部 `Eq (a^1)` を照合して得た成分型 `a` である．形状と添字をそろえて比較できることを確認し，対応する全成分が等しければ真を返す．`same x y := x == y` の制約は比較する型そのものに残り，型は `{Eq a^p} a^p -> a^p -> Bool` になる．

```text
[|1,2|] == [|1,3|]                     -- False
tensorMap2 (==) [|1,2|] [|1,3|]        -- [|True,False|]
def eqV := (==) [|1,2|]                 -- Integer^p -> Bool
eqV 1                                   -- False
def pred1 x := x * 2 - 10 == x           -- Integer^p -> Bool
pred1 10                                -- True
pred1 [|10,11|]                         -- False
tensorMap pred1 [|10,11|]               -- [|True,False|]
filter pred1 [9,10,11]                  -- [10]
filter pred1 [[|9,10|],[|10,10|],[|10,11|]]  -- [[|10,10|]]
def h2 x := let u := x+x in x == x
h2 [|10,11|]                            -- True
```

`eqV` は第一引数でテンソル用の等値比較が決まる．`pred1` は各成分について算術を行い，結果のベクトルと入力を一度比較する．`filter` は要素ごとに一つの真偽値を要求するので，ベクトルを要素とするリストにもこの述語を使える．`h2` では使わない和にも加算の制約が残り，等値比較は入力全体について行う．

メソッドの入力がクラスの型変数なら，その型変数にテンソル型を入れた場合も調べる．成分型が確定していればインスタンスの前提まで検査する．未確定なら一致し得るインスタンスの制約を残し，使用時に解く．例えば次の加算は成分型で，等値比較は和全体の型で解決する．

```text
def f x y := (x+y) == x
f : {Eq a^(p∨q), AddSemigroup a} a^p -> a^q -> Bool
f [|1,2|] [|0,1|]             -- False
tensorMap2 f [|1,2|] [|0,1|]  -- [|True,False|]
```

インスタンスの頭部と前提は正規化した型で照合する．`Pair a a^1` の第1フィールドはスカラー型である．`Pair a^p a^1` なら `Pair Integer^1 Integer^1` にも合致する．`[a]` を頭部とする宣言も，要素にテンソルを許す場合は `[a^p]` と書く．重複する頭部を拒否する．

クラス宣言とデータ型宣言の仮引数には，渡された型引数全体を当てはめる．例えば `data Box a := Box a` のフィールドには `Box Integer^1` なら `Integer^1` が入る．構築子の推論型は `a^p -> Box a^p` である．

継承したメソッドを含め，どのメソッドでも型にクラス引数の外側の指数が残る場合に限りテンソルインスタンスを許す．クラスの仮引数を `U` と書くと，`U^1 -> Bool` では区別が消え，`U^1 -> U` なら結果で区別できる．

```text
class Score a where
  score : a -> Integer
instance Score Integer where
  score x := 1
instance Score (Integer^1) where
  score x := 1 + tensorRank x
score 0           -- 1
score [|1,2|]     -- 2
```

`score : {Score a^p} a^p -> Integer` の実装は引数の静的な型で選ぶ．動作保存の定理は，包含により同じ値を渡せる実装が，部分適用を含め同じ観測結果を与えると仮定する．この例の二つの実装はどちらも階数0で 1 を返す．この一致は型検査からは導けない．

### 直接の仮引数とデータのフィールド

```text
def konstT x := True                     -- a^p -> Bool
def viaKonstT b := konstT (not b)         -- Bool^p -> Bool
def isScalar x := tensorRank x < 1        -- a^p -> Bool
def viaIs b := isScalar (not b)           -- Bool^p -> Bool
def shapeNot b := tensorShape (not b)     -- Bool^p -> [Integer]
def testNot b := if not b then 1 else 0   -- Bool -> Integer
viaKonstT [|True,False|]                 -- True
konstT (not [|True,False|])              -- True
viaIs [|True,False|]                     -- False
shapeNot [|True,False|]                  -- [2]
testNot [|True,False|]                   -- [|0,1|]
```
仮引数の成分型と指数の制約を一緒に集める．一つの値が必要な構文やフィールドが指数を固定しない限り，演算の入力で許される指数をすべて残す．例えば `x + 1` では，入力 `x` が `Integer^p` なら，結果は `Integer^(p∨0) = Integer^p` である．結果の形状を調べても，リストに格納しても，捨てても，この関係は同じである．`tensorShape` や `tensorRank` から内側へ持ち上げの要求を伝える必要はない．
`not b` の型は `Bool^p` であり，`konstT` にも `isScalar` にもそのまま渡せる．`viaKonstT` は計算したベクトルを一度捨て，`viaIs` は階数を一度調べる．

受け取る側の型が `T^1` で，包含によって値をそのまま渡せるとき，渡す式の指数 `r` に必要な条件は `r ≤ 1` である．`r = 0` と `r = 1` の両方が残る．

```text
data Whole := Whole Integer^1
def pack x := (x, Whole x)             -- Integer^p -> Pair Integer^p Whole
def get w := case w of Whole t -> t    -- Whole -> Integer^1
def first z := case z of Pair x y -> x
first (pack 3)                         -- 3 : Integer
get (Whole 3)                          -- 3 : Integer^1
if first (pack 3) < 5 then 1 else 0    -- 1
```

`pack` の第一成分は元の型を保ち，`get` で取り出す値には宣言されたフィールドの型が付く．`Whole (foldl (+) 0 xs)` の場合も，`xs` の型は `[Integer^p]^q`，和の指数は `p∨q` となる．

`if` の条件，整数範囲の両端，`case` の照合対象はそれぞれ一つの真偽値，整数，外側のデータ値を要求する．この要求は別名と分岐の全枝に伝わり，テンソルも受け取れる使い方に優先する．構文自体を持ち上げない．両枝の型が同じならその型を保ち，異なる場合はまず包含で共通型を求める．通常の関数には真偽値が結果でも通常の適用規則を使う．

例えば，次の二つの定義はリストを同じようにたどるが，受け取った関数の結果を使う位置が異なる．

```text
def map k xs := case xs of
  []        -> []
  x :: rest -> k x :: map k rest
def filter pred xs := case xs of
  []        -> []
  x :: rest -> if pred x then x :: filter pred rest else filter pred rest
```

`map` は結果をリストに格納するので `(a^p -> b^q) -> [a^p] -> [b^q]` となる．`filter` は一つの真偽値で各要素を残すか決めるので `(a^p -> Bool) -> [a^p] -> [a^p]` となる．`p = 1` としてテンソルの要素を渡す場合も，述語は要素全体について一つの真偽値を返す必要がある．

```text
def mapInc xs := case xs of
  []        -> []
  x :: rest -> inc x :: mapInc rest
mapInc [[|1,2|],[|3,4|]]  -- [[|2,3|],[|4,5|]]
map tensorShape [[|1,2|]] -- [[2]]
```

再帰版では `case` がリストの外側を一つに固定する．先頭要素の指数 `p` は自由で，`inc` の入出力に同じ指数を使う．

```text
ignore x := let v = x+1 in True
ignore : Integer^p -> Bool
ignore 2                 -- True
ignore [|2,3|]           -- True
filter ignore [[|2,3|]]  -- [[|2,3|]]

isZero0 x := x == 0                            -- Integer^p -> Bool
isZero0 [|0,5|]                                -- False
tensorMap isZero0 [|0,5|]                      -- [|True,False|]

isZero x := if x > 0 then False else x == 0    -- Integer -> Bool
isZero [|0,5|]                                 -- [|True,False|]
keepNonZero x := if isZero x then 100 else x    -- isZero の入力は Integer
keepNonZero : Integer -> Integer
keepNonZero [|0,5|]      -- [|100,5|]

pairId x := (x+1, id x)                         -- id の入力は型変数
pairId : Integer^p -> (Integer^p, Integer^p)
pairId [|1,2|]           -- ([|2,3|],[|1,2|])

applyBoth k x := (x+1, k x)                     -- 受け取った関数 k の入力は a^p
applyBoth : (Integer^p -> b^q) -> Integer^p -> (Integer^p, b^q)
applyBoth tensorShape [|1,2|]  -- ([|2,3|], [2])
applyBoth inc [|1,2|]          -- ([|2,3|], [|2,3|])

single x := mapInc [x]                          -- mapInc の要素は Integer^p
single : Integer^p -> [Integer^p]
single [|1,2|]           -- [[|2,3|]]

addVec x := x + [|10,20|]                       -- 加算の相手がテンソル
addVec : Integer^p -> Integer^1
addVec 5                 -- [|15,25|]
addVec [|1,2|]           -- [|11,22|]

hIf x k := if k x > 0 then 1 else 0             -- k の入力と x で指数を共有する
hIf : a^p -> (a^p -> Integer) -> Integer
hIf [|1,-2|] inc                                -- 型エラー
tensorMap (\x -> hIf x inc) [|1,-2|]            -- [|1,0|]
hIf [|1,-2|] (\t -> length (tensorShape t))     -- 1
```

`isZero0` では `Eq` のテンソルインスタンスがベクトル全体を `0` と比較する．長さ2のベクトルと階数0の値は形状が異なるので，結果は一つの `False` である．各成分を比較するには `tensorMap isZero0` と書く．`isZero` では `if` の条件に一つの `Bool` が必要で，`>` は整数のテンソルを全体で比較できない．そこで `x` は `Integer` に決まり，ベクトルを渡すと `isZero` 全体を各成分に適用する．

`ignore` では `x+1` の結果を捨てるので，整数でもベクトルでも一つの `True` を返す．`applyBoth` は `x` と `k` の入力型を共有し，`addVec` は加算で添字を揃える．`hIf` の条件は `k` の結果に整数一つを要求する．先にベクトルを渡すと `a` は `Integer^1` になり，`k` には `Integer^1 -> Integer` が必要になる．形状を調べる関数はこの型で使える．`inc` はベクトルに対してベクトルを返すため，この型では使えない．

指数を明記した入力に渡す計算結果は，その指数がどのように生じたかによらず，全体として渡す．`isScalar` の `a^p` は `tensorRank` の入力から，`mapInc` の要素の指数はフィールドの持ち上げから，`apply` の `a^p` は受け取った関数の型から生じるが，呼び出す側の定義はどれも同じに扱う．同じ型を持つ二つの関数は，呼び出す側の定義に同じ型を与える．

```text
def apply f x := f x                       -- (a^p -> b^q) -> a^p -> b^q
def rankNext x := apply tensorRank (x + 1) -- Integer^p -> Integer
rankNext [|1,2|]                           -- 1
singleNext x := mapInc [x + 1]             -- Integer^p -> [Integer^p]
singleNext [|1,2|]                         -- [[|3,4|]]
```

部分適用に名前を付けても，残りの入力には元の引数列の指数を保つ．`konstT x := True` と `apply konstT` はともに `a^p -> Bool` である．どちらも `p` を省いた注釈は拒否する．また，リスト全体を受け取る `tensorRank` と各要素を全体として受け取る `map tensorRank` は，それぞれ異なる位置に指数を持つ．[全体として使う位置の規則と例](tensor-typing-rules.md) に，どこで加算を持ち上げるかを示す．

### 引数の順番と部分適用

`f x y` は `(f x) y` として型付けする．`f x` の時点で `x` を丸ごと渡せるなら，その渡し方を確定する．`y` は残っている型変数や指数を具体化できる．どの具体化でも合わなければ型エラーになる．部分適用に名前を付けても同じ規則を使う．クラス制約を持つ関数でも，`x` をそのまま受け取れるインスタンスがあると決まれば，後から `y` に合わせて `x` の成分型のインスタンスに切り替えることはできない．

`hIf` の `k x` を `k (x + 1)` に替えると，加算によって `x` の成分型が `Integer` に決まる．`k` の入力の指数は `x` と等しく，条件節は `k` の結果に整数一つを要求する．

```text
def hc x k := if k (x + 1) > 0 then 1 else 0
hc : Integer^p -> (Integer^p -> Integer) -> Integer
def vec := [|1,-2|]
def check := hc vec                  -- (Integer^1 -> Integer) -> Integer
hc vec inc                           -- 型エラー
check inc                            -- 型エラー
check tensorRank                     -- 1
hc vec (\t -> length (tensorShape t)) -- 1
tensorMap (\x -> hc x inc) vec       -- [|1,0|]
```

`hc vec` ではベクトルを丸ごと渡せるので `p=1` に決まる．`tensorRank` は和 `[|2,-1|]` の階数を返せる．`inc` で各成分を調べるには `tensorMap` を明記する．

```text
def hcK k x := if k (x + 1) > 0 then 1 else 0
hcK : (Integer^p -> Integer) -> Integer^p -> Integer
hcK inc                              -- Integer -> Integer
hcK inc vec                          -- [|1,0|]
hcK tensorRank vec                   -- 1
```

`hcK inc` では，`inc` が整数一つを返せる `p=0` に決まる．残る関数がスカラーを要求するため，次の適用で `hcK inc` を各成分に適用する．`hcK tensorRank` では `p` が自由に残る．`map inc` でも，`inc` の結果を格納するリストの要素はスカラーでもベクトルでもよいので，リストを渡すまで指数が自由に残る．

### リストや関数のテンソルを渡す場合

```text
mapFlip xs f := case xs of
  | []        -> []
  | x :: rest -> f x :: mapFlip rest f
mapFlip : [a^p] -> (a^p -> b^q) -> [b^q]     -- map の型の引数の順を入れ替えたもの
mapFlip [1,2] [|inc, inc|]     -- [|[2,3],[2,3]|]
mapFlip [|[1,2],[3,4]|] inc    -- [|[2,3],[4,5]|]

observe k x := (tensorShape k, k x)            -- 関数全体の形状を調べる
observe : (a^q -> b^r)^p -> a^q -> ([Integer], b^(p∨r))
observe [|inc, inc|] 2         -- ([2], [|3,3|])
```

## 5. 畳み込みと型の共有

受け取った関数には，一回の呼出しの中で使うすべての値を受け取れる最小の入力型を要求する．

```text
def twice f x := f (f x)
twice : (a^(p∨q) -> a^p) -> a^q -> a^p
twice inc [|1,2|]         -- [|3,4|]
twice tensorRank [|1,2|]  -- 0
def addVec x := x + [|10,20|]
twice addVec 1            -- [|21,41|]
```

`f x` の指数を `p`，`x` の指数を `q` とする．`f` の入力の指数 `r` に対し，一回目は `q ≤ r`，二回目は `p ≤ r` が必要なので，最小の解は `r = p∨q` である．`twice tensorRank` ではベクトルの階数 1 にもう一度 `tensorRank` を適用し，整数の階数 0 を得る．このとき `(p,q) = (0,1)` である．`twice addVec 1` では一回目の結果 `[|11,21|]` を二回目の入力にするので，`(p,q) = (1,0)` となる．

`foldl` は累積値の入力・関数の結果・最終結果に同じ `b^p` を使う．リスト要素は独立した `a^q` である．`p` は初期値の式の正確な型ではなく，初期値を受け取る累積値型の指数である．

```text
foldl (+) 0 [[|1,2|],[|10,20|]]
  -> foldl (\u v -> tensorMap2 (+) u v) 0 [[|1,2|],[|10,20|]]
  -- [|11,22|] : Integer^1

foldl (\acc t -> acc + tensorRank t) 0 [[|1,2|],[|3,4|]]
  -- 2 : Integer
```

前者は `p=q=1`，後者は `p=0,q=1` の具体化を使える．前者の `0` は値と式を変えない**階数0の包含（rank-0 inclusion）**でテンソル型の累積値として受け取る．次の反復でも累積値型は変わらない．要素がテンソルであるだけで最終結果をテンソルにしない．`foldl` のリスト引数にリストのテンソルが来るときは，`foldl` 全体を持ち上げる．

部分適用では，渡した引数から決まった型と指数を残りの関数型に代入する．`map inc` と再帰版 `mapInc` はともに `[Integer^p] -> [Integer^p]` となる．呼出し側で渡す値の型を `[Integer^p]^q` と書くと，`p` は要素の指数，`q` はリスト自体の指数である．`q=1` なら，その適用位置でリストごとに関数を呼び出す．

```text
def each := map inc                         -- [Integer^p] -> [Integer^p]
def sum := foldl (+) 0                      -- [Integer^p] -> Integer^p
def inspect xs := tensorShape (map inc xs)  -- [Integer^p]^q -> [Integer]
def t := [|[1],[2,3]|]
each t                                      -- [|[2],[3,4]|]
inspect t                                   -- [2]
sum [1,2]                                   -- 3
sum [[|1,2|],[|10,20|]]                     -- [|11,22|]
sum t                                       -- [|1,5|]
sum [|[[|1,2|]],[[|3,4|]]|]                 -- [|[|1,2|],[|3,4|]|]
```

`sum` の四例は順に `(p,q) = (0,0), (1,0), (0,1), (1,1)` である．一回の畳み込みで累積値の指数を `r` とすると，初期値は `0 ≤ r`，更新は `r ∨ p ≤ r` を要求する．入力ごとに最小の `r = p` を選び，リストの外側の軸を加えて `p ∨ q` を得る．指数は軸の本数を表さない．最後の例の形状は `[2,2]` である．

`def total xs := foldl (+) 0 xs` では，本体で `xs` を渡す位置に条件 `q` が付くため，型は `[Integer^p]^q -> Integer^(p∨q)` となる．

```text
-- 上で定義した sum の二つの使用
(if sum [1,2] < 5 then 1 else 0, sum [[|1,2|]])  -- (1,[|1,2|])
```

最初の使用は `p=0` で `(+)` を使い，`if` の条件は一つの真偽値になる．二つ目の使用は `p=1` で `tensorMap2 (+)` を使う．一回の畳込みでは，すべての反復で同じ加算を使う．

```text
sum [1,2]                -- 3
sum [[|1,2|],[|3,4|]]    -- [|4,6|]
```

どちらも入力はリストである．二番目の結果がテンソルになるのは，要素に対して選んだ `p=1` を返り値でも使うためである．

仮引数として受け取った関数は，一回の呼出しの中では一つの型で使う．本体の全使用・転送・再帰が同じ型と値を共有し，使う位置ごとに挿入を選び直さない．使い方が複数ある場合は，階数0の包含を使ってそのすべてを受け取れる型にする．テンソルを渡す適用が一つでもあれば，入力はテンソル型になる．渡す関数は，渡す時点で一度だけその型に合わせる．

```text
gp k xs := (map k xs, k 0)
gp : (Integer^p -> b^q) -> [Integer^p]^r -> ([b^q]^r, b^q)

gp inc [1,2]
  -- ([2,3], 1) : ([Integer], Integer)
gp inc [[|1,2|]]
  -> gp (\t -> tensorMap2 (+) t 1) [[|1,2|]]
  -- ([[|2,3|]], 1) : ([Integer^1], Integer^1)
```

`k` は `map` に渡す位置でも `k 0` でも同じ型 `Integer^p -> b^q` を持つ．要素がテンソルなら `p=1` で，`inc` を渡す時点で `Integer^1 -> Integer^1` に具体化する．`k 0` の `0` は階数0の包含で渡す．結果の `1` は値を変えずに `Integer^1` 型を持つ．

```text
twin f := (f 0, f [|1|])
twin : (Integer^1 -> b^q) -> (b^q, b^q)

twin inc         -- (1, 2) : (Integer^1, Integer^1)
twin tensorShape -- ([], [])  : ([Integer], [Integer])
```

`twin` の本体は `f` にテンソルを渡すので，`f` の入力はテンソル型である．`inc` は渡す時点で包み，両方の適用が同じ関数を使う．`tensorShape` はそのまま渡す．どちらの場合も `0` は階数0として渡す．

関数の受け渡しでは，入力と結果に共通する型変数をたどり，どの値が呼び出されるかを調べる．パターンで新たに関数を取り出すときは，枝内の全使用から一つの型を決め，必要な変換を束縛時に一度行う．すでに受け取った関数を格納し，取り出す場合は，その型と変換を引き継ぐ．

```text
data Box a := Box a
def get box := case box of Box h -> h
def small x := x < 1
def runBox box := case box of Box h -> h [|1,2|]
def guardBox box := case box of Box h -> if h 0 then h [|1,2|] else False
runBox (Box small)       -- [|False,False|]
guardBox (Box small)     -- 型エラー
guardBox (Box isScalar)  -- False

def direct k := k [|1,2|]
def viaBox k := (get (Box k)) [|1,2|]
direct inc                          -- [|2,3|]
viaBox inc                          -- [|2,3|]
tensorShape (viaBox [|inc,inc|])    -- [2,2]
tensorShape ([|inc,inc|] [|1,2|])   -- [2]
```

`guardBox` はベクトルを受け取って一つの真偽値を返す関数を要求する．`direct` と `viaBox` はともに `(Integer^1 -> a^p) -> a^p` であり，受け取った関数を取り出した後に変換を選び直さない．`inc` は `p=1` で引数全体を受け取る．最後から二番目は `viaBox` 自体を持ち上げるので，各 `inc` がベクトル全体を受け取る．最後は関数のベクトルを直接呼ぶので，それぞれの `inc` が整数を一つ受け取る．

スカラーに適用した結果をスカラー型のまま使いたい場合は，定義した関数を直接使うか，仮引数を分ける．`let` で定義した関数とトップレベルで定義した関数は，使用ごとに型を選ぶ．

```text
let f = inc in (f 0, f [|1|])    -- (1, 2) : (Integer, Integer^1)

twinTwo f g := (f 0, g [|1|])
twinTwo inc inc                  -- (1, 2) : (Integer, Integer^1)
```

定義の本体で，定義済みの関数を条件付きの値に適用する位置（`mapInc` の `inc x`，`shapeNot` の `not b`）と，高階関数に渡す位置（`sum` の `(+)`）では，条件に応じて操作が変わる．コンパイラは具体化の際に，各位置の操作を辞書（隠れた引数として渡す値）に格納する．一引数なら操作の選択を「この位置で成分ごとに適用するか」というフラグで実装できる．指数 `p` は型の具体化を指定する情報であり，入力がテンソルでも通常の適用を選ぶことがある．受け取った関数をテンソルの引数に持ち上げるかどうかを，適用ごとに選ぶことはない．

一般化は，周囲に捕捉されていない型変数と指数変数を使用ごとに新しくする．再帰中の型は一般化しない．`def s := foldl (+)` と `def sum := s 0` に分けても，未確定の指数と加算を渡す位置を記録し，`sum` の使用ごとに指数を決める．部分適用を一般化するのは，渡した引数の個数が，関数の定義の先頭に並ぶラムダ式の数より少ない場合である．組み込みの関数では実装が保証する個数を使う．メソッドでは，宣言の引数列の長さだけから本体の評価を遅らせてよいと判断しない．`foldl` と同じ型を持つ再帰的な定義 `myFold` に対する `def sumB := myFold (+) 0` も，使用ごとに指数を決める．

### 入力と結果の指数の関係

```text
def compose f g x := f (g x)
compose : (a^p -> b^q) -> (c^r -> a^p) -> c^r -> b^q
compose inc inc [|1,2|]                -- [|3,4|]
compose tensorRank inc [|1,2|]         -- 1
compose inc tensorRank [|1,2|]         -- 2
compose tensorRank tensorRank [|1,2|]  -- 0
```

`g x` の型が `a^p` なら，`f` の入力の指数 `s` は `p ≤ s` を満たせばよい．渡す値は一つなので，必要な最小の入力型は `a^p` である．実際の `f` はそれより広い入力型を持っていてもよい．`compose tensorRank tensorRank` では，外側の `tensorRank` はテンソルも受け取れるが，渡される値は整数である．`compose f f x` と書くと，同じ `f` に `x` と `f x` が渡るので，`twice` と同じ型を得る．

```text
def small x := x < 1
def negateAt k := if k 0 then (\x -> not (k x)) [|1,2|] else False
negateAt : (Integer^p -> Bool) -> Bool^(¬p)
negateAt small     -- [|True,True|]
negateAt isScalar  -- True
```

条件節が `k` の結果を一つの真偽値に固定する．`p=0` なら無名関数を整数ごとに呼び，`p=1` ならベクトル全体に対する判定を一度だけ反転するので，結果の指数は `¬p` になる．

## 6. 推論と生成

定義を一度型付けし，型の等式，包含，クラス制約，変換の条件，挿入位置を保存する．使用ごとに一般化した変数だけを新しくし，定義の本体を調べ直さない．候補を比較するときは，全候補に共通する制約から決まる値や等式をまとめて代入できる．例えば `p ≤ q` と `q ≤ p` の両方が必要なら，`q` を `p` で置き換える．一つの候補だけが要求する等式はほかの候補に使わない．

1. 本体が要求するスカラーとテンソル全体を保つ．関数をそのまま格納できればその形を選ぶ．実引数は左から順に調べ，それまでの制約の下で丸ごと渡せる値はそのまま渡す．後の引数から先の引数に写像を追加することはできない．
2. 静的な型でメソッドを選ぶ．必要なら包含で受け取れる型のうち最小のものを求める．整数リストに対して `[Integer^1]` と `[Integer]^1` しか候補がなければ，どちらも他方に含まれないので拒否する．
3. 関数を生成する呼出しをその結果の使用より先に扱う．指数を共有する要求や循環する要求は一緒に解く．入力を固定したとき，成功するすべての挿入位置の集合に含まれる成功集合を選ぶ．そのような集合がなければ曖昧な使用として拒否する．別の入力に対する選択は一般化で残す．

### 部分適用と関数のテンソル

同じ引数列のスカラー入力で持ち上げを始めたら，後続のスカラー入力も同じ成分ごとの適用に参加する．テンソル全体を受け取れる引数は各成分で共有する．例えば `g : Integer -> Integer^p -> Integer -> Integer` の第一引数にベクトル `a` を渡すと，`g a` は `\y z -> tensorMap2 (\x w -> g x y w) a z` と同じ計算を行う．[引数の順番と部分適用](#引数の順番と部分適用)の `hc vec` では，第一引数を丸ごと渡せるのでこの位置に写像を挿入しない．

```text
def f x y := x + y
def a := [|1,2|]
def b := [|10,20|]
def fs := f a
tensorShape fs                 -- []
fs b                           -- [|11,22|]
tensorShape (tensorMap f a)    -- [2]
def plus := [|(+),(+)|]
tensorShape (plus a)           -- [2]
plus a b                       -- [|11,22|]
```

`fs` は残りの引数を待つ一つの関数である．関数部 `F` の型が `(A -> B)^1` なら，`F x` は `tensorMap2 (\f u -> f u) F x` として計算し，結果の型は `B^1` となる．スカラー引数は各関数で共有する．

```text
def h x := [|\y -> x+y, \y -> x+y+100|]
h : Integer^p -> (Integer^q -> Integer^(p∨q))^1

h [|1,2|] [|10,20|]
  -- [|[|11,12|],[|121,122|]|]
```

`h` の二つの関数は同じ `x` を捕捉する．一つ目に `y=10`，二つ目に `y=20` を渡す．各関数の加算は `x` の成分をたどる．

関数と引数で添字を省略すると，同じ位置の成分を組にする．各関数にベクトル全体を渡すには `tensorMap` を明記する．関数と引数に異なる添字を付けると，二つの軸が残る．

```text
def ops := [|inc,inc|]
ops [|1,2|]                         -- [|2,3|]
tensorMap (\f -> f [|1,2|]) ops     -- [|[|2,3|],[|2,3|]|]
tensorShape (ops_i [|1,2,3|]_j)     -- [2,3]
def positive x := if x > 0 then True else False
[|positive,positive|] [|1,-2|]    -- [|True,False|]
[|(+),(+)|] [|1,2|] [|10,20|]   -- [|11,22|]
```

`inc`，`positive`，`(+)` のいずれでも，関数のベクトルを直接呼ぶと同じ位置の成分が対応する．

外微分 `d` は微分形式の係数を微分し，結果を反対称化する演算である．例えば `A = y dx + 3x dy` の係数を `[|y,3x|]` とし，偏微分のベクトル `[|∂x,∂y|]` と係数のベクトルに異なる添字を付けると，微分の方向を行，係数の位置を列とする行列 `[[0,3],[1,0]]` を得る．非対角成分の差 `3 − 1 = 2` が `dA` の係数である．同じ位置だけを組にすると二つの零しか得られない．

一次式 `ax+by` を `(a,b)` とすれば，整数だけでこの例を実行できる．`dx` は組の第一成分，`dy` は第二成分を取り出す．`m_1_2` は第 1 行第 2 列を表す．以下の `d` は外微分の係数を返す．

```text
def fst t := case t of Pair a b -> a
def snd t := case t of Pair a b -> b
def dx t := fst t
def dy t := snd t
def coeffs := [|(0,1),(3,0)|]
def d cs := let m := [|dx,dy|]_i cs_j in m_1_2 - m_2_1
d coeffs                            -- 2
```

### 評価順と辞書

論文のコア言語は値呼びで，関数式と実引数をこの順に一度ずつ評価する．一般化した型のメソッドを必要とする関数の定義は，実装を渡す隠れた引数（辞書）を取る．例えば `m : {C a} Integer -> a -> a` の部分適用 `def applyOne := m 1` は `{C a} a -> a` を持ち，`applyOne 2` と `applyOne True` は別々の辞書を受け取れる．辞書は持ち上げる引数列に含めない．独立の束縛は使わなくても右辺を一度評価する．中間式を命名する場合も辞書を受け取る範囲を保つ．入出力，参照，ポートなどの副作用を伴う入力を自動で持ち上げない．

`def sum := foldl (+) 0` では，初期値を渡すとリストを待つ関数ができる．初期値を求める式は束縛時に一度評価する．スカラーの `0` は階数 0 の包含により，累積値の指数が 0 でも 1 でもそのまま渡せる．リストを渡すたびに，その要素の型から加算の方法を決める．例えば `0` を `length []` に替えても長さは一度しか求めない．初期値の評価が失敗すれば，`sum` が未使用でも失敗する．一般の部分適用で関数を返す前に行う計算も，後の呼出しまで遅らせない．

## 7. 型注釈，構築，添字と縮約

定義の見出しとラムダ式の仮引数は，データにも関数にも同じ検査を行う．まず仮引数の注釈を外して本体を推論し，書かれた型をまとめて検査する．受理後も呼出し側には推論した型を公開する．データ型のフィールドとクラスメソッドの型は，推論に先立って与える宣言である．

式の注釈でも見出しでも，データ内や関数引数内を含め，推論した入力の指数とその共有関係を保つ．型変数を具体化するときには，その型構造でクラス制約が許す指数の組合せをすべて保つ．結果の型も一致させ，包含によって型を広げる注釈は拒否する．

注釈でも `a` は `a^0` を意味する．推論された `id : a^p -> a^p` に対して `(id : a -> a)` はテンソルの入力を失うため拒否する．`(id : Integer^p -> Integer^p)` は成分型を具体化しても入力と結果の指数を保つ．`foldl` の累積値と要素の独立な指数を一つにまとめると，整数を初期値としてベクトルのリストを畳み込む型を失う．

`twice` では，受け取る関数 `f` に `x` と `f x` の両方を渡す．従って `f` の入力の指数は，それぞれの指数 `q` と `p` の論理和になる．

```text
if (twice : (a^(p∨q) -> a^p) -> a^q -> a^p) tensorRank [|1,2|] < 1 then 1 else 0  -- 1
(twice : (Integer^(p∨q) -> Integer^p) -> Integer^q -> Integer^p)
(twice : (Integer^p -> Integer^p) -> Integer^p -> Integer^p)  -- 型エラー
```

最初の二つの注釈は四通りの組合せを保つ．特に `tensorRank` では `(p,q) = (0,1)` を使える．最後の注釈は `p≠q` の場合を失う．

```text
def split x := (x, tensorCells x)   -- a^p -> Pair a^p [a]
split 3                             -- (3,[3])
split [|1,2|]                       -- ([|1,2|],[1,2])
(split : a -> Pair a [a])           -- 型エラー
```

`tensorCells` は成分をリストで返す．`split` の左の値の型は `a^p`，右の各要素の型は `a` である．この区別はベクトルを渡すと値に現れる．`split` では左の値と右の各要素の指数が一致しないため，`^p` を省けない．

クラス制約でも同じ検査を行う．例えば `{Eq a^p} a^p -> a^p -> Bool` は制約と両入力で一つの指数を共有する．整数に具体化するなら `Integer^p -> Integer^p -> Bool` と書ける．両方を `Integer` に固定するとテンソル全体の比較を失い，別々の `p` と `q` にすると共有を失う．

```text
(konstT : Bool^p -> Bool) [|True,False|]      -- True
(isScalar : a -> Bool) [|True,False|]         -- 型エラー
(konstT : Bool -> Bool)                       -- 型エラー
(isScalar : Bool^p -> Bool) [|True,False|]     -- False
(id : a^p -> a^p) [|1,2|]                    -- [|1,2|]
(contract : a^p -> [a^p]) [|1,2|]                -- [[|1,2|]]
(id : Integer -> Integer)                     -- 型エラー
(id : Integer^p -> Integer^p) [|1,2|]        -- [|1,2|]
((==) : Integer^p -> Integer^p -> Bool) [|1,2|] [|1,3|]  -- False
((+) : Integer -> Integer -> Integer) [|1,2|] 1  -- [|2,3|]
def sameInt (x : Integer) (y : Integer) := x == y   -- 型エラー
def sameInt := \(x : Integer) (y : Integer) -> x == y  -- 型エラー
tensorMap2 (==) [|1,2|] [|1,3|]              -- [|True,False|]
```

`id` の `a` を `Integer` に固定するとテンソルを受け取る選択を失う．加算は整数に具体化しても成分ごとに計算する位置を保てる．等値比較は整数テンソルの実装も使えるため，二つの `sameInt` はともにその選択を失う．

```text
def addVec x := x + [|10,20|]                  -- Integer^p -> Integer^1
def narrow (x : Integer) := x + [|10,20|]      -- 型エラー
def addOne := \(x : Integer) -> x + [|10,20|]  -- 型エラー
addVec [|1,2|]                                -- [|11,22|]
tensorMap addVec [|1,2|]                      -- [|[|11,21|],[|12,22|]|]
def sizes xs := tensorShape (length xs)
(sizes : [a^q]^p -> [Integer]) [|[1],[2,3]|]    -- [2]
(sizes : [a^q] -> [Integer])                    -- 型エラー
```

単独の値や返り値の最も外側について，推論された `T^p` または `T^1` を `T` と書いて階数0を表明できる．返り値では呼出しごとに組立て前，適用式では組立て後に検査する．失敗は規定の階数エラーであり，このエラーが起きないためには利用者の表明が正しいことを仮定する．

```text
contract     : a^p -> [a^p]
contractWith : (a^p -> a^p -> a^p) -> a^p -> a^p
def contractWith f t :=
  case contract t of
    []      -> t
    x :: xs -> foldl f x xs
def c := contractWith (+)    -- {AddSemigroup a} a^p -> a^p
c 3                          -- 3 : Integer
c [|[|1,2|],[|7,8|]|]~_i     -- [|8,10|] : Integer^1

def dot u v := contractWith (+) (u * v)
-- {AddSemigroup a, MulSemigroup a} a^p -> a^q -> a^(p∨q)
dot 2 3                      -- 6 : Integer
dot [|1,2|]~i [|10,20|]_i    -- 50 : Integer^1
```

`contract t` は，上下両方の印が付いた軸（`~_i` など）の位置を固定して切り出した値をリストにする．該当する軸がなければ `[t]` を返す．`contractWith f t` は先頭の値を初期値として，残りを左から順に `f` でまとめる．切り出した値も途中の結果も次の累積値になるため，これらの型は同じ指数を共有する．

部分適用 `c` の指数は使用ごとに決まる．`c 3` は加算を行わず，行列の例では二つの行を `tensorMap2 (+)` で足す．`dot` では積の指数 `p∨q` を縮約でも保つ．型には添字名や上下の印を記録しないため，ベクトルの内積は値が整数でも型は `Integer^1` になる．

テンソルの構築では，成分を全体として受け取り，外側の形状 `S` と共通する内側の形状 `R` を `S ++ R` に結合する．成分の形状と添字列の不一致は実行時エラーであり，それを避けるために外側の写像へ変更しない．リスト内部はたどらない．公開する軸長は正整数，空の形状 `[]` は階数0である．組立てと添字の処理を終えた配列の成分が一つなら，その成分自身を返す．`tensorShape [|10|]` は `[]` であり，`[|10|] == 10` と `10 == [|10|]` はともに `True` になる．複数の成分を持つ形状 `[1,2]` や `[2,1]` の軸は保持する．`[|[1,2],[3]|]` はリストを成分とするテンソルである．

```text
(\x -> [|x, x+10|]) [|1,2|]
  -- [|[|1,2|],[|11,12|]|]
(\x -> [|x,10|]) [|1,2|]
  -- 形状エラー
tensorMap (\x -> [|x,x+10|]) [|1,2|]
  -- [|[|1,11|],[|2,12|]|]
```

省略した添字には，明示された名前と衝突せず対応位置で共有する名前を補う．同名の軸では先に現れる軸の長さを使う．後の軸が長ければ余分な成分を使わず，短ければ形状エラーになる．`[|1,2|] + [|10,20,30|]` は `[|11,22|]`，左右を交換すると形状エラーである．異なる名前では組合せをすべて取る．追加添字は先頭の連続した名前付き軸を保ち，`withSymbols` は導入した名前だけを除く．

## 8. 証明と検証

証明の目標は，[宣言的な型付け規則](tensor-typing-rules.md)について，停止性・健全性・完全性・主要型性，通常の型構造の保存，任意の合法な具体化での生成と型保存，評価結果の型保存，式と階数0での計算の保存，共有と順序独立性，添字・形状・境界の保証を示すことである．クラスを使わず，宣言と検査後の注釈がテンソルを要求しない場合の通常の型推論との比較は，同じ引数列と注釈の検査の下で証明済みである．主要型，動作保存，変換の共有と順序独立性については，[証明のロードマップ](../../type-tensor-mech/README.md#証明のロードマップ)に証明済みの範囲と残る課題を示す．

[証明の対応](../../type-tensor-mech/docs/details.md)は各定理の仮定と結論を，[残る課題](../../type-tensor-mech/docs/open-problems.md)は一般定理に必要な証明を示す．例の検査では推論型，挿入位置，値，規定のエラーを確認する．
