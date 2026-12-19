# Egison 用語集

Egison の論文（英語版・日本語版），Lean による機械化（`~/PL/type-pm-mech`，`~/PL/type-tensor-mech`），Egison インタプリタの
コメントと利用者向けメッセージで使う用語の一覧である．ここに載せた語を使い，§7 の「使わない語」は使わない．

## 決め方と使い方

- パターンマッチの語は，APLAS 2018 論文（`~/PL/pm-paper/egison.tex`）で定義された語を使う．
  そこにない語は Programming 2020 論文（`~/PL/pmo-paper3/main.tex`）の語を使う．
- 日本語訳は `~/PL/pm-paper/ja/main.tex` の訳語に合わせる．日本語版では，重要語の初出で「訳語（英語）」を併記する．
- 専門用語は初出で定義してから使う．定義していない略称，開発中のコード名，作業単位の名前を
  論文・ドキュメント・ユーザーへの報告に持ち込まない．
- 用語を変えたら，このファイルと，`~/PL/type-pm-paper` の `CLAUDE.md`・`AGENTS.md`・`example-correspondence.md` を合わせて更新する．
- 日本語で matching は「パターンマッチ」と書き，「照合」とは書かない．条件を調べるだけでなく，
  成功時にパターン変数へ値を束縛する処理であることを初出で説明する．実際の宣言と掲載内容を比べる作業は「一致確認」と書く．
- テンソル論文（`~/PL/type-tensor-paper`）の用語は §9 にまとめ，使わない語は §7 の二つ目の表に置く．

## 1. パターンマッチ

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| pattern matching / matching | パターンマッチ | ターゲットがパターンの条件を満たすか調べ，成功した場合にパターン変数へ値を束縛する処理．Egisonでは一つのパターンとターゲットに対して複数の束縛が得られることがある． |
| matcher | マッチャー | パターンの解釈を与える第一級の値． |
| matcher expression | matcher式 | `matcher` で始まる式．matcher literal とは書かない． |
| matcher definition | マッチャー定義 | matcher式とそのマッチャー節の全体． |
| matcher clause | マッチャー節 | `pp as e with dataClauses` の形の節． |
| primitive-pattern pattern | プリミティブパターンパターン | マッチャー節の左辺．ハイフン付きで書く．メタ変数は pp． |
| pattern hole | パターンホール | プリミティブパターンパターン中の `$`．ネクストパターンを受け取る位置．根にあってもフィールドにあってもどのパターンも受け付ける． |
| value-pattern pattern | バリューパターンパターン | `#$val`．利用者のバリューパターンの値を束縛する． |
| next pattern / next matcher / next targets | ネクストパターン／ネクストマッチャー／ネクストターゲット | パターンホールごとに次のパターンマッチに渡すもの． |
| next-matcher expression | ネクストマッチャー式 | マッチャー節の `as` の後の式．構文上の制限はなく，型だけを要求する． |
| primitive-data-match clause | プリミティブデータマッチ節 | ターゲットを分解してネクストターゲットのリストを返す節． |
| primitive-data pattern | プリミティブデータパターン | プリミティブデータマッチ節の左辺．メタ変数は dp． |
| catch-all clause | キャッチオール節 | 最後に置く `$ as something with ...` の節．最後にあるので，それより前のマッチャー節が受け付けなかったパターン（パターン変数やワイルドカードなど）だけを受け取る． |
| general matcher clause | 一般のマッチャー節 | プリミティブパターンパターンの根がコンストラクタで，その全フィールドがパターンホールであるマッチャー節（リストの族では `[]`，`$ :: $`，`$ ++ $`）．根にそのコンストラクタを持つすべてのパターンを受け付ける．網羅性の条件は，宣言された各コンストラクタにこの節を要求する． |
| specialized matcher clause | 特殊化したマッチャー節 | 根がコンストラクタで，一般のマッチャー節でないマッチャー節（`$ :: _`，`#$val :: $`，`_ ++ $ :: _` など）．一般のマッチャー節より前に置き，特定の形のパターンだけを受け付ける．網羅性の条件には数えない． |
| match clause | マッチ節 | `match`・`matchAll` の各節． |
| target | ターゲット | パターンマッチの対象となる値． |
| pattern constructor | パターンコンストラクタ | パターン族に属するコンストラクタ（nil，cons，join など）． |
| data constructor | データコンストラクタ | 値を作るコンストラクタ． |
| pattern variable / wildcard / value pattern | パターン変数／ワイルドカード／バリューパターン | `$x`／`_`／`#e`． |
| generic pattern | 汎用パターン | パターンコンストラクタを選ばないパターン．generic はこの語にだけ使い，定理などの「一般の」は general と書く． |
| and-pattern / or-pattern / not pattern | andパターン／orパターン／否定パターン | |
| alternatives | 選択肢 | orパターンの枝．branch は探索の枝にだけ使う． |
| conjuncts | 連言肢 | andパターンの両側． |
| non-linear pattern | 非線形パターン | 先に束縛した変数を後のバリューパターンで参照するパターン． |
| non-free data type | 非自由データ型 | multiset や set のように，同じ値に複数の表し方があるデータ型． |
| loop pattern / sequential pattern / pattern function | ループパターン／逐次パターン／パターン関数 | |
| matching atom / matching state | マッチングアトム／マッチングステート | パターンマッチの途中状態．アトムはパターン，マッチャー，ターゲットの組，ステートは未処理のアトムと環境と既に得た束縛を持つ． |
| matching result | マッチ結果 | |
| successful matching result | 成功するマッチ結果 | 探索木の経路で区別する．occurrence とは書かない． |
| search tree | 探索木 | マッチングステートを節点とする木． |
| binary reduction tree | 二分簡約木 | 節点はステートのリスト．左の子は先頭のステートの後続のリスト，右の子は残りのステートのリスト．単に reduction tree（簡約木）とも書く． |
| fair enumeration | 公平な列挙 | 可算無限個のマッチ結果をすべて有限の位置に出す列挙． |
| pattern-match-oriented programming | パターンマッチ指向プログラミング | |

## 2. 型システム

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| capability | 能力 | κ．マッチャーが解釈できるパターン族を表す． |
| Any | Any | パターンコンストラクタを一つも許さない能力．`something` の能力． |
| `(Any for T)` | `(Any for T)` | パターンコンストラクタのフィールドで，ターゲット型 T の上の能力 Any を表す．フィールドには能力を書き，ターゲット型は能力から補うが，Any だけはターゲット型を定めないので `for` で型を添える．型だけのフィールド（`even Integer`）は書けない． |
| target type | ターゲット型 | τ．マッチャーが調べる値の型． |
| matcher type | マッチャー型 | `Matcher κ τ`．κ と τ は「能力とターゲット型」と呼ぶ（「添字」とは書かない）． |
| pattern type | パターン型 | ⟨κ, τ, Δ⟩．パターンが要求する能力とターゲット型と，導入する束縛． |
| binding list | 束縛リスト | Δ．相異なる束縛 x : τ の順序付きリスト． |
| type context / initial type context | 型文脈／初期型文脈 | Γ／Γ₀．実行時の ρ だけを environment（環境）と呼ぶ． |
| closed program | 閉じたプログラム | 宣言列と本体式からなる P = (d̄, e) のうち，本体 e の自由変数が Γ₀ の名前に限られるもの．型推論は宣言を検査して得た Σ の下で本体 e を扱う． |
| scheme / instance | スキーム／インスタンス | σ／inst(σ)．型スキームとも書く．クラスの実装を指す instance は §9.2 を参照． |
| sort | ソート | 型変数と能力変数の二種類．説明なしで使わない． |
| normalization / normal form | 正規化／正規形 | `normalize`． |
| definitional equality | 定義的等式 | `Matcher (κ₁,…,κₙ) (τ₁,…,τₙ) ≡ (Matcher κ₁ τ₁, …, Matcher κₙ τₙ)`（n ≥ 2）． |
| requirement pair | 要求対 | κ ⊣ τ．フィールドや結果が要求する能力とターゲット型の対． |
| pattern family | パターン族 | 宣言された族はこれだけ．データ側は data type． |
| data type | データ型 | |
| capability constructor | 能力コンストラクタ | 各パターン族が導入する能力の構成子（リストの族では [κ]）． |
| signature | シグネチャ | Σ．すべての宣言の一覧（データ型とデータコンストラクタ，パターン族とパターンコンストラクタ，各コンストラクタのスキーム）．この意味だけに使い，一つのコンストラクタの型は scheme（スキーム），型注釈は type annotation（型注釈）と書く． |
| declaration conditions | 宣言条件 | 宣言（シグネチャ）に課す条件．整形式の条件と実行時安全性のための追加条件を，ともに論文の §3.1 で説明する． |
| well formed (signature) | 整形式（なシグネチャ） | 宣言が通常の有効範囲と引数の個数の条件を満たすこと（§3.1）．宣言的型付けと型推論が前提とする． |
| conditions for runtime safety | 実行時安全性のための条件 | 実行時の結果だけが仮定する追加の宣言条件（§3.1．組み込みのリスト・真偽値・unit 型が組み込みの値だけを持つこと，スキームの結果が量化変数を定めること．データコンストラクタでは量化変数が結果の直接の引数，パターンコンストラクタでは量化した型変数がターゲット型に現れる）． |
| type annotation | 型注釈 | プログラマが書く型．signature とは書かない． |
| pattern declaration | パターン宣言 | `inductive pattern` 宣言．frozen pattern signature とは書かない． |
| root capability | 根の能力 | o．プリミティブパターンパターンの根のコンストラクタから得る能力． |
| expected capability | 期待能力 | b．根では none（根の期待能力）． |
| matcher tuple / tuple of matchers | マッチャーのタプル | 通常のタプルの型付けを使う．第一級の値として扱うものは first-class matcher tuple（第一級のマッチャーのタプル）．日本語では「マッチャータプル」とは書かない． |
| forced matcher tuple | 強制済みのマッチャーのタプル | 実行時にネクストマッチャーを強制した構造．第一級のマッチャーのタプルと区別する． |
| tuple | タプル | product（積）とは書かない． |
| type agreement | 型の一致 | |
| declarative typing | 宣言的型付け | |
| static conditions | 静的条件 | StaticChecks が表す条件（形成条件，網羅性，ValueBeforeHole）． |
| formation conditions / coverage | 形成条件／網羅性 | |

## 3. 等式と単一化

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| equality constraints | 等式制約 | 概念として使う． |
| equation generation | 等式生成 | 規則と節の名前（Equation Generation，Equation-generation rules）． |
| substitution | 代入 | S．型変数を型へ，能力変数を能力へ写す． |
| solution | 解 | 等式 E のすべての等式を満たす代入． |
| most general | 最汎 | E の解であって，他のすべての解がこの解にさらに代入して得られるもの（型の一致は正規化後に判定する）． |
| most general unifier | 最汎単一化子 | mgu(E)．最汎な解（代入）．手続きの単一化器と区別する． |
| unifier | 単一化器 | 等式を解く手続き．solver は SAT solver にだけ使う． |
| total | 全域 | どの入力でも停止し，解または失敗を返すこと．complete（完全性）と区別する． |
| worklist | 作業リスト | まだ処理していない等式のリスト． |
| fresh variable | 新鮮な変数 | `freshInst` はスキームの量化変数を新鮮な変数で置き換える． |
| equate | 等置する | |
| occurs check | 出現検査 | |
| expansion / distribution | 展開／分配 | マッチャー型とタプル型の等式を成分ごとの等式に置き換えること／能力とターゲット型がすでに同じ要素数のタプルのマッチャー型を分けること． |
| principal type / principality | 主要型／主要型性 | 許される型を過不足なく表す型／推論型がその性質を持つこと．テンソルの挿入も扱う場合は §9.2 を参照．|
| generalization | 一般化 | `let` で周囲の環境から独立な変数を量化し，使用ごとに具体化できるようにすること（Gen）． |
| monomorphic / polymorphic | 単相／多相 | |
| soundness / completeness | 健全性／完全性 | complete は完全性の意味だけに使う．「全体」の意味は whole／full． |

## 4. 評価と実行時

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| fuel | 燃料 | 評価の上限．単一化の step bound は別の語として残す． |
| runtime safety | 実行時安全性 | 型の付いたプログラムが動的型エラーを起こさないこと．「実行安全性」とは書かない． |
| progress | 進行性 | 実行が完了していなければ，次の実行ステップが存在すること．「前進」とは書かない． |
| dynamic type error | 動的型エラー | 実行時の型エラー．stuck は Lean の評価器の結果名としてだけ書く．動的型エラーの意味で shape error は使わない（テンソル論文の形状エラーは §9.4）． |
| delayed computation | 遅延計算 | suspension とは書かない． |
| evaluated result | 評価結果 | cache／cached とは書かない． |
| weak-head value | 弱頭値 | |
| call-by-need evaluation | 必要呼び評価 | |
| the Egison interpreter | Egisonインタプリタ | production とは書かない． |
| type checker / strict mode | 型検査器／厳格モード | 厳格モードは `--type-check-strict`． |

## 5. 機械化（Lean）

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| the formalized type system | 形式化した型システム | |
| Lean's inference function `infer` | Lean の推論関数 `infer` | |
| numbers that name type variables and capability variables | 型変数と能力変数を表す番号 | `Supply` の上限の対象．「添字（indices）」とは書かない． |
| de Bruijn indices | 束縛位置を表す番号 | 局所変数の表現． |
| position | 位置 | ソース列の要素の位置．「添字（index）」とは書かない． |
| AI coding assistant | AI のコーディング支援ツール | Lean の証明を書いた Claude（Anthropic）と Codex（OpenAI）．論文では §4 の冒頭の段落の末尾で述べる． |

Lean の識別子は論文の語に合わせ，長い語は論文のメタ変数の略記を使う．

| 対象 | 識別子 |
| --- | --- |
| プリミティブパターンパターン | `PPat`，`PPatTyping`，`firstClause` |
| プリミティブデータパターン | `DPat`，`DPatTyping` |
| プリミティブデータマッチ節 | `DataClause` |
| マッチャー節 | `MatcherClause`，`MatcherClause.mk` |
| バリューパターンと束縛の条件 | `PPat.value`，`valueBindings`，`valueBeforeHole` |
| マッチャー式 | `Expr.matcher` |
| タプル型 | `Ty.mkTuple` |
| 動的型エラーとその不在 | `dynamicTypeError`，`*_no_dynamic_type_error` |
| 遅延計算と評価結果 | `DelayedComputation`，`evaluated` |
| 探索経路で区別したマッチ結果 | `MatchingPathResult` |
| 遅延列 | `LazyStream` |
| マッチャーのタプル | `MatcherTuple` |
| データ型とパターン族 | `DataType`，`PatternFamily` |
| 要求対とパターンコンストラクタのスキーム | `RequirementPair`，`PatternCtorScheme` |
| 正規化後の等しさ | `NormalizedEq` |
| 通常節に結果がない場合の節 | `else` |

静的条件は真偽値の関数 `staticChecks` と命題 `StaticConditions` の二つで表し，`staticConditions_iff_staticChecks` が両者の同値を示す．

## 6. Egison インタプリタ（Haskell）の識別子

識別子，コメント，利用者向けメッセージまで同じ語に揃える．CLI のオプション名は外部仕様なので変えない．

| 対象 | 識別子 |
| --- | --- |
| 要求対 | `RequirementPair`，`requirementCapability`，`requirementTarget` |
| パターン関数スキーム | `PatFuncScheme`，`patFuncCapBinders`，`patFuncTyBinders`，`patFuncParams`，`patFuncResult` |
| データ型 | `DataType`，`DataTypeId`，`dataTypeOf`，`mkDataType` |
| 能力コンストラクタ | `CapabilityConstructor…` |
| プリミティブパターンパターン | `PPat`，`inferPPat` |
| プリミティブデータマッチ節と網羅性 | `PD…`，`dataClauses`，`dataClausesExhaustive`，`MatcherDataClausesNotExhaustive` |
| バリューパターンのスコープ | `MatchValuePatternScope` |
| マッチャーのタプル | `…MatcherTuples` |
| 通常節に結果がない場合の処理 | `matchElse…` |
| 単一化で区別する変数 | `rigid`，`quantified` |
| 生成する能力変数の名前の接頭辞 | `ppatCap`，`requirementCap` |

## 7. 使わない語と言い換え

| 使わない語 | 代わりに使う語 |
| --- | --- |
| indices／添字（マッチャー型の κ と τ） | capability and target type（能力とターゲット型） |
| indices／添字（型変数・能力変数の番号） | numbers that name type variables and capability variables（型変数と能力変数を表す番号） |
| binding indices | de Bruijn indices（束縛位置を表す番号） |
| index／添字（列の要素の位置） | position（位置） |
| product／積 | tuple（タプル） |
| matcher literal | matcher expression（matcher式） |
| production（実装を指す語） | the Egison interpreter（Egisonインタプリタ） |
| public | 使わない |
| interface | 「パターンがマッチャーに要求するもの」「マッチャーが提供するもの」と言い換える |
| solver（SAT solver 以外） | unifier（単一化器） |
| stuck（Lean の結果名以外），shape error（動的型エラーの意味） | dynamic type error（動的型エラー）．テンソル論文の shape error（形状エラー）は §9.4 の別の語 |
| occurrence（マッチ結果の意味） | successful matching result（成功するマッチ結果）．occurrence は要素の出現などの普通の意味だけ． |
| structural constructor／structural position | pattern constructor／constructor position．structural は値の構造比較だけに使う． |
| complete（全体の意味） | whole／full（whole match expressions など） |
| branch（orパターンの枝） | alternatives（選択肢） |
| observed type（単一化） | 解を適用する結果型 |
| header | primitive-pattern pattern |
| arm | primitive-data-match clause |
| Int（組み込みの整数型．論文の型の表記） | Integer（Egison の型名に合わせる．Lean の識別子 `Ty.int` はそのまま．規則名 T-Int・G-Int は整数リテラルの規則の名前なので残す） |
| essential clause（一般のマッチャー節の意味） | general matcher clause（一般のマッチャー節）．essential は序論の「本質的なループ」と紛れる |
| refinement clause（特殊化したマッチャー節の意味） | specialized matcher clause（特殊化したマッチャー節）．refinement は refinement type と紛れ，結果の多重性を変える節もあるので不正確 |
| capture | value-pattern pattern |
| matcher bundle | forced matcher tuple（強制済みのマッチャーのタプル） |
| マッチャータプル（日本語） | マッチャーのタプル |
| cursor | lazy stream |
| former（data former／pattern former） | data type／pattern family |
| dual | requirement pair（要求対） |
| pattern-function dual，dual scheme | pattern-function type，pattern-function scheme（パターン関数スキーム） |
| suspension | delayed computation（遅延計算） |
| cache／cached | evaluated result（評価結果） |
| frozen signature，frozen pattern signature | pattern declaration（パターン宣言） |
| signature（一つのコンストラクタの型の意味） | scheme（スキーム） |
| signature（型注釈の意味） | type annotation（型注釈） |
| constructor signature | signature（シグネチャ） |
| 実行安全性 | 実行時安全性 |
| corpus／コーパス（評価・検査に使うプログラムの集合） | programs used for evaluation（評価対象のプログラム集合）／programs checked（検査対象のプログラム群） |
| callback（パターンマッチの分解を行う関数を指す語として） | decomposition function |
| payload | 使わない |
| 開発コード名（milestone 5.x，Paper 1，mech4，theorem axis，artifact 5.x，D14 など） | 内容で述べる．先行研究は「Egi と Nishiwaki~\cite{...}」のように内容と引用で指す |

テンソル論文（§9）で使わない語と言い換え．上の表の public，solver，「全体」の意味の complete なども同論文に適用する．

| 使わない語 | 代わりに使う語 |
| --- | --- |
| 独立した規則・導出・判断，independent（型推論の手続きを参照しないという意味） | declarative typing rules（宣言的な型付け規則）．数値計算や具体化の「独立」は普通の意味で使ってよい |
| コールバック，渡された関数，高階引数，関数引数，callback，supplied function | function argument（引数として渡す関数，渡す関数） |
| 変換関数，adapted function | converted function（変換後の関数） |
| 変換（総称の意味），自動変換，テンソルの変換，変換結果，adapt，transformation | insertion（挿入），挿入後の式．「変換」は「渡す関数の変換」にだけ使う |
| 受入れ，受け入れ，昇格，admission（階数 0 の意味） | rank-zero inclusion（階数0の包含） |
| supported，grounded，demand | tensor requirement（テンソルの要求） |
| 固定されたテンソル仮引数，fixed tensor parameter | parameter of tensor type（テンソル型の仮引数） |
| 保存型，保存した型，内部の型，注釈（推論の内部データの意味），saved types | types of subexpressions（部分式の型）．「保存」は型の保存と保存性にだけ使う |
| 報告型，候補型，報告する，reported type | inferred type（推論した型），「推論する」「返す」 |
| 生成項，生成した項，生成式，generated term | generated expression（生成した式） |
| 最大の連続適用，適用全体，適用の列，spine | application chain（連続適用） |
| 補完，completion（挿入の意味．「補完済みの定義」など） | insertion（挿入）．「補完」は添字補完にだけ使う |
| 公開入口，公開推論，public entry point | combined inference（統合型推論） |

## 8. 規則名と操作名

- 規則名: T-PPHole，T-PPValue，T-DataClause，T-MatcherClause，T-Matcher，T-MatchClause，T-PTuple，P-Tuple，U-Matcher-Tuple
  （宣言的規則は T-，等式生成規則は G-・P-，単一化は U- で始める）．
- 操作名・述語名: firstClause，firstDataClause，nextTargets，Next，Targets，ValueBeforeHole，CapOK，EvidenceOK，collectSome，
  StaticChecks，CapEq，Evidence，freshInst，mgu，substitutionEquations，normalize，inst，Gen．
- 規則名・数式・コード・`\cite`／`\label` のキーは日本語版でも変えない．

## 9. テンソルの型推論と評価

テンソル論文（`~/PL/type-tensor-paper`）の本文・要旨・図表では，操作の名前と，何を保証するかを具体的に述べる．
同論文では以下の用語を用いる．一つの概念に一つの語を使い，初出で定義する．
同論文で使わない語は §7 の二つ目の表にまとめる．実装を参照する場合は，コードにある識別子をそのまま使う．
論文では使わず，type-tensor-mech の文書でだけ使う語には，その旨を記す．

規則は [テンソルの設計仕様](design/tensor-types.md) と [宣言的な型付け規則](design/tensor-typing-rules.md) にまとめる．
論文の表1から，各関数の型の導出と使用例をたどれる．

- **型の読み方（論文 §2）**　`T^p` の指数とテンソルの階数は別の量である．指数 1 は階数0も許す（§9.1，§9.4）．
- **持ち上げと推論（論文 §3–5）**　`inc x := x + 1` なら，挿入位置は本体の加算，挿入条件は `x` の指数 `p` である．`map inc` にベクトルのリストを渡したときも，成分をたどるのはこの加算である（§9.1，§9.3）．
- **注釈，規則，保証（論文 §6–8）**　型を具体化すること，注釈を検査すること，型付けの候補から選ぶことを区別する（§9.2）．

### 9.1 型推論と挿入

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| conditional tensor type | 条件付きテンソル型 | `T^p` は `p=0` なら `T`，`p=1` なら成分型が `T` のテンソル型 `T^1` である．型変数 `a` は外側の指数が 0 の型を表し，`a^0` と同じ意味を持つ．例えば `Integer` と `[Integer^1]` はどちらも `a` に代入できる．整数ベクトルは `a^p` で `a = Integer`，`p = 1` と表す． |
| exponent | 指数 | `T^p` の `p` を指す．値は 0 または 1 で，論理和 `p∨q`，論理積 `p∧q`，否定 `¬p` も使える．指数に現れる変数を指数変数（exponent variable）と呼ぶ．同じ型を一度使うとき，同じ変数にはすべて同じ値を代入する． |
| outer exponent | 外側の指数 | 型の一番外側に付く指数．`[Integer^p]^q` では `q` を指す．指数のない型の外側の指数は 0 である． |
| ordinary type structure | 通常の型構造 | 指数を消した型の構造．例えば `Integer^p -> Integer^q` からは `Integer -> Integer` を得る．指数を別に推論するため，この段階で `p` や `q` は 0 に固定されない． |
| rank-zero inclusion | 階数0の包含 | `S ⪯ T` は `S` の値をそのまま `T` で渡せること．スカラー型 `A` では `A^p ⪯ A^q` と `p ≤ q` が同値である．関数の入力では向きが逆になり，`A^1 -> B` を `A -> B` として使える． |
| least upper bound (join) | 最小共通型 | `A ⊔ B` は `A` と `B` の両方を含む最小の型．例えば `[Integer] ⊔ [Integer^1]` は `[Integer^1]` である．関数の入力では包含の向きが逆になるので，両方の入力型に含まれる最大の型を使う． |
| least input type | 最小の入力型 | 同じ入力に渡る値をすべて受け取れ，ほかの制約も満たす型のうち，どの候補の入力型にも含まれる型．`twice f x := f (f x)` では `x` と `f x` の指数が `q` と `p` なら，`f` の入力に必要な最小の指数は `p∨q` である． |
| scalar input | スカラー入力 | 指数の値を決めた後で，外側の指数が 0 の入力の型（`Integer`，`[a]`，関数型など）．テンソルを渡すには持ち上げが要る．外側の指数が 1 の入力はテンソル全体を受け取る． |
| whole tensor | テンソル全体 | テンソルを一つの値として扱うこと．外側の指数を 1 に具体化した入力は，テンソル全体を受け取れる． |
| tensor requirement | テンソルの要求 | 受け取る位置が `T^1` であること．階数 0 の包含で `T` を渡せるため，供給する式の指数は 1 に固定しない．例えば `data Whole := Whole Integer^1` の下で `\x -> Whole (x+1)` は `Integer^p -> Whole` となる． |
| direct parameter | 直接の仮引数 | 定義自身の仮引数．型と指数は本体のすべての使用に共通である．例えば `if` の条件に使う真偽値は，その形状を調べる箇所があっても `Bool` 型になる． |
| field | フィールド | データの構成要素．リストの要素がテンソルでも，リスト自体は一つのスカラー値である．パターンで取り出した値の型はその束縛の全使用で共有する． |
| lifting | 持ち上げ | スカラー入力にテンソルを渡すため，関数を成分ごとに適用すること．同じ引数列で後続するスカラー入力も対象に含める．テンソル全体を受け取る入力では各呼出しが同じ値を使う． |
| outer lifting | 外側の持ち上げ | 呼出し側で関数全体を持ち上げること．例えばリストのベクトルに `map inc` を適用すると，各リストについて `map inc` を一度ずつ呼ぶ． |
| insertion | 挿入 | 式に `tensorMap` や `tensorMap2` の呼出しを加えること．持ち上げ，渡す関数の変換，関数のテンソルの適用で使う． |
| insertion site | 挿入位置 | プログラム中で成分ごとの適用を挿入できる位置．`inc` の `x + 1` や `shapeNot` の `not b` が例である． |
| guard | 挿入条件 | ある位置で写像を挿入するときに 1 になる論理式．定義の推論時に求め，使用ごとに型と一緒に具体化する．整数の加算では，左右の指数を `p`，`q` とすると `p∨q` である． |
| generated expression | 生成した式 | 挿入の結果として実行する式．「項」とは書かない．挿入の前後を対比するときは「挿入前の式」「挿入後の式」と書いてよい． |
| conversion constraint | 変換条件 | 渡す関数の元の型から，受け取り側の型へ許可された変換で合わせられるという条件．入力と結果を照合し，同じ関数の使用は型と値を共有する． |
| inference without insertion | 挿入なし型推論 | 入力式に挿入を行わずに型を求める．利用者が明示した `tensorMap` は使える．通常の Hindley–Milner 型推論とは区別する． |
| inference with automatic insertion | 自動挿入型推論 | 挿入を許し，型と実行する式を求める．必ず何かを挿入するという意味ではない． |
| combined inference | 統合型推論 | 型と挿入条件を同時に求める処理．Lean の文書で使う．式の推論は `TypeTensor.Conditional.Symbolic.Source.infer` を参照． |
| dictionary passing | 辞書渡し | メソッドや成分ごとの加算など，選んだ演算をまとめた値（辞書）を隠れた引数として渡すこと．持ち上げる入力の数に辞書を含めない． |
| shared body | 共有本体 | 一度型付けした定義から生成する本体．型と指数の具体化を変えても同じものを使い，渡す辞書だけを変える． |
| specialization | 特殊化 | 既知の辞書を経由する呼出しをその操作に置き換え，不要になった辞書引数を取り除く最適化．受理にも実行にも必須ではない． |

### 9.2 型付け規則と導出

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| core language | コア言語 | 型推論と実行の規則を定めるために，論文で扱う言語．関数に引数の値を渡す値呼びを用いる． |
| declarative typing rules | 宣言的な型付け規則 | 推論手続きを参照せず，式にどの型と挿入を認めるかを定める規則． |
| source typing / core typing | ソースの型付け／コアの型付け | ソースの型付けは，挿入を認める位置を定める宣言的な型付け規則．コアの型付けは，`tensorMap` が明示された式（挿入前後の式）と実行時の値の型付け Γ ⊢ e : τ．論文では使わず，type-tensor-mech の文書で使う． |
| typing / derivation | 型付け／導出 | 一つの式への型と挿入の与え方．例で説明する節では「型付け」，規則の節では「導出」と書く．一つの式に複数ありうる． |
| type class / method | 型クラス／メソッド | 型クラスは型に応じて実装する演算を宣言する．その演算がメソッドである．例えば `Eq` は `(==)` を宣言する． |
| class constraint / instance | クラス制約／インスタンス | `{Eq a^p}` は `a^p` で等値比較が使えるという要求である．その型での実装を与えるのがインスタンスである． |
| instance head | インスタンス頭部 | インスタンス宣言で，クラス名とその実装を選ぶ型を記した部分．`instance {Eq a^0} Eq (a^1)` では `Eq (a^1)` を指す． |
| visible type | 外から見える型 | クラス制約を除いた型．`{Eq a^p} a^p -> a^p -> Bool` なら `a^p -> a^p -> Bool` である．入力が同じ指数を共有することも型の一部である． |
| type scheme | 型スキーム | 使用ごとに選べる型変数と指数変数を量化した型．型の等式，包含，クラス制約，渡す関数の変換の条件を伴う． |
| instantiation | 具体化 | 使用箇所で型スキームの変数に型や指数を代入すること．同じ代入を挿入条件にも適用する． |
| admissible instantiation | 許される具体化 | 型スキームの制約，型の共有，挿入位置の規則を満たす具体化． |
| inferred type | 推論した型 | 型推論が返す型．日本語では「推論型」とも書く．「報告型」「報告する」とは書かない． |
| candidate | 候補 | 型付けの候補は，各部分式に与える型と写像の挿入位置の組である．インスタンスなど，別の候補を指すときは対象を明記する． |
| preference | 優先条件 | 候補を比較するときに優先する条件．例えば引数をそのまま渡せること．その段階で個別に満たせる条件をすべて同時に満たす候補がなければ，その比較では候補を除かない． |
| least set of insertions | 挿入位置の最小集合 | 優先条件による比較の後，すべての候補が挿入を必要とする位置を集める．その位置だけに挿入する候補があれば，その集合が最小となる．なければ曖昧なため拒否する．挿入の回数だけでは決まらない． |
| principal scheme | 主要型スキーム | 具体化と包含によって，規則が選ぶ型と生成した式を過不足なく表す型スキーム． |
| value form | 値の形 | 束縛の右辺のうち，一般化する形．ラムダ式，定数，型スキームを持つ名前と，定義の先頭に並ぶラムダ式の数より少ない個数の引数を渡した部分適用を指す．組み込みの関数と利用者の定義を区別しない． |
| parameter annotation | 仮引数の型注釈 | 定義の見出しやラムダ式で，推論後の入力型に対して検査する型．推論した入力の指数と，クラス制約が許す指数の組合せを保つ． |
| rank-zero assertion | 階数0の表明 | `T^p` や `T^1` と推論された値や結果に `T` と注釈し，実行時に階数0であることを検査すること．入力型と挿入位置を保つ．表明が外れれば階数エラーになる． |
| method agreement | メソッドの一致 | 共通の入力に対する二つの実装の動作が，部分適用を含む各段階で一致するという仮定．動作保存に用いる． |
| proof goal | 証明目標 | 論文が，証明すべき性質として述べる言明．証明済みの定理とは区別する． |
| type soundness | 型の健全性 | 型検査に通ったプログラムは，演算に誤った型の値を渡したために失敗することがない．評価についての具体的な保証は「型安全性」を参照． |
| type safety | 型安全性 | 自由変数がなく型の付いた式の評価は，その型の値を返すか，規定のエラーを報告するか，停止しない．形状や添字の不整合と階数0の表明の失敗は実行時に検出する． |
| behavior preservation | 動作保存 | 二つの計算を同じ型で使うと，同じ値か同じエラーを得るか，両方が停止しないこと．どの挿入や注釈について，どの仮定の下で示すかを明記する． |
| first-order insertion | 一階の挿入 | ソースの構成子を保ち，引数として渡す関数を新たなラムダ式で包まずに，適用の周囲へ成分ごとの演算だけを加える挿入． |

### 9.3 適用

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| parameter list | 引数列 | 定義の型を推論した時点で結果側に連続する矢印の入力．結果の型変数を後から関数型に具体化して現れる入力は，別の列に属する． |
| application chain | 連続適用 | `f x y` のように引数を続けて渡す式．`(f x) y` と読み，左から順に各引数を調べる．関数の型に含まれる引数列とは区別する． |
| partial application | 部分適用 | 引数列の先頭の一部だけを渡すこと．既に行った持ち上げを保ち，渡した引数から決まる型と指数を残りの型に代入する．`map inc` の型は `[Integer^p] -> [Integer^p]` となる． |
| defined function expression | 定義済みの関数の式 | 型スキームを持つ名前を具体化したもの，ラムダ式，それらに引数列の途中まで引数を渡した式．一つの関数を自動で持ち上げられるのはこの場合である．関数のテンソルには成分を組にする規則を使う．受け取った関数，分岐で選んだ関数，引数列を使い切った適用が返した関数は含まない． |
| function argument | 引数として渡す関数 | 別の関数に引数として渡す関数（`foldl (+) 0 xs` の `(+)`）．初出でこう書き，二度目から「渡す関数」と書く． |
| received function | 受け取った関数 | 仮引数として受け取るか，パターンでフィールドから取り出して束縛した関数．一回の呼出しで型と変換を一つに決め，転送，格納と取り出し，再帰を通じて共有する． |
| conversion of a function argument | 渡す関数の変換 | 受け取る側が要求する入力と結果の型に合わせ，必要なら渡す関数を一度だけ持ち上げること．真偽値のベクトルを要素とするリストで `map testNot` を使うと，`map` には `tensorMap testNot` が渡る． |
| wrap | 包む | 渡す関数の変換で，関数 `f` を `\t -> tensorMap f t` の形の関数にすること．関数式は一度だけ評価して束縛し，包んだ関数でその値を共有する． |
| alias | 別名 | `let y = x in …` のように，既存の値に付けた別の名前．元の値の型と指数の共有関係を保つ．一般化した指数は別名の使用ごとに具体化する． |
| scalar function / tensor function | スカラー関数／テンソル関数 | 具体化した入力の型に注目する．スカラーを要求する関数／テンソルを丸ごと受け取れる関数．複数の入力の扱いが異なる場合は，どの入力を指すかを明記する． |
| tensor of functions | 関数のテンソル | `(A -> B)^1` 型の値．適用では各関数と引数の対応する成分を組にし，スカラーの引数は共有する．関数自体が引数全体を受け取れるときも同じ規則を使う． |
| parameter of tensor type | テンソル型の仮引数 | 型が `T^1` に決まっている仮引数（`data Whole := Whole Integer^1` の構築子 `Whole` の引数など）． |
| tensor-typed position | テンソル型の位置 | `T^1` 型の仮引数，テンソル構築式の成分，添字参照の対象など，テンソル型を要求する位置．包含で渡せる場合は供給側の型を保つ． |
| position where a value is used whole | 全体として使う位置 | 値を成分に分けずに渡す位置．`tensorRank (x + 1)` では和全体を渡す．加算を持ち上げる条件は加算の入力型から決まる． |
| value derived from a parameter | 仮引数に由来する値 | 仮引数の値や，束縛，分岐，格納と取り出し，他の関数の呼出しを通じてその値から得た値．入力型の共有を説明するときは，どの型変数や指数が共有されるかを示す． |

### 9.4 テンソルの式，操作，添字，評価

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| tensor construction | テンソル構築式 | 成分となる式を並べてテンソルを作る式．Egison の `[e1,...,ek]` はリストを表す．初出で記法を説明する．literal／リテラルとだけ書かない．操作を指すときは「テンソル構築」と書く． |
| `tensorMap` / `tensorMap2` | 操作名をそのまま使う | テンソルのスカラー成分ごとに関数を適用する操作と，その二引数版．プログラマが書いた呼び出しと挿入した呼び出しを区別する場合も，操作名を述べる． |
| map / apply componentwise | 写像／成分ごとに適用する | 関数を各成分に適用して結果を組み立てること．「写像を挿入する」は `tensorMap` や `tensorMap2` の呼出しを補うこと．リストに対する関数名 `map` と区別する． |
| `Integer` | 整数型 | テンソル論文の数値型．任意精度の整数に対する加算・減算・乗算を扱う．Leanでは `Int` で表す． |
| rank | 階数 | テンソルの軸の本数．スカラーは 0，ベクトルは 1，行列は 2 である．型には含めず，実行時の情報とする． |
| shape | 形状 | テンソルの各軸の長さを並べたリスト．スカラーの形状は `[]`． |
| index reduction | 添字簡約 | スカラー関数をテンソルに適用するとき，その関数を成分の演算に使ってテンソル積を取り，結果に同じ名前の添字があればその添字について対角成分を取る規則． |
| contraction | 縮約 | 上下両方の印が付いた軸に沿って切り出した値をまとめる操作．`contract` は切り出した値をリストで返し，`contractWith f` はそれらを左から順に `f` でまとめる． |
| symbolic index | シンボリックな添字 | 軸に付ける名前と，上付き・下付き・上下両方の印の組．添字を指して「ラベル」「軸ラベル」「シンボル」とは書かない． |
| numeric index | 数値添字 | テンソルの一つの軸に沿って成分を選ぶ番号．ソースの添字は1から数える．シンボリックな添字は軸に名前を付ける．数値添字にも上下の印を付けられるが，成分選択はその印によらない．幾何学の座標とは区別する．論文では使わず，type-tensor-mech の文書で使う． |
| index tuple | 添字の組 | 各軸における整数の位置を並べたもの．配列の内部表現では0から数えることを明記する． |
| index completion | 添字補完 | 省略した添字に名前を補うこと．ordinary completion（通常の補完）は対応する位置で名前を共有し，disjoint completion（非共有補完）は互いに異なる名前を与える．type-tensor-mech の文書は前者を「一様補完」と書く．「補完」はこの意味だけに使う． |
| typing of evaluation results | 評価結果の型付け | 値呼びの大ステップ意味論で，$e : t$ かつ $e \Downarrow v$ ならば $v : t$ となる性質．結果は値または定義済みの実行時エラー．大ステップ評価の結果についての保証であり，小ステップの型保存・進行性とは区別する．論文では使わず，type-tensor-mech の文書で使う． |
| termination, array bounds, and fresh index names | 停止性，配列参照の範囲，添字名の衝突回避 | 添字処理の実装についての個別の保証を述べる．階数や数値添字の範囲を型で管理する保証と混同しない．「安全性」とだけ書かない． |
| shape error | 形状エラー | 軸長や添字列が合わないテンソルの構築・演算が返す実行時エラー． |
