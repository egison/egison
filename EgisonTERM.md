# Egison 用語集

Egison の論文（英語版・日本語版），Lean による機械化（`~/PL/type-pm-mech`），Egison インタプリタの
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
| scheme / instance | スキーム／インスタンス | σ／inst(σ)．型スキームとも書く． |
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
| principal type / principality | 主要型／主要型性 | |
| generalization | 一般化 | let での Gen． |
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
| 受入れ，受け入れ，昇格，admission（階数 0 の意味） | rank-0 inclusion（階数 0 の包含） |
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

規則の正本は [テンソルの設計仕様](design/tensor-types.md) である．型推論の手続きを参照しない形の規則は [宣言的な型付け規則](design/tensor-typing-rules.md) に置く．関数型を実引数で具体化し，すべてのクラス制約を同時に満たせるかを調べて，どの入力を成分ごとに渡すかを決める．

### 9.1 型推論と挿入

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| insertion | 挿入 | `tensorMap`・`tensorMap2` の呼び出しを式に加えること．スカラー関数にテンソルを渡す場合（持ち上げ）と，高階関数にスカラー関数を渡す場合（渡す関数の変換）の二つに分ける．定義の本体内で生成する挿入も，対象となる適用に応じてこの二つに分類する．「変換」は総称に使わない． |
| insertion site | 挿入位置 | 挿入を行いうる適用の位置．定義を型付けするときに記録する．指数の値に応じて挿入の有無が変わる位置を conditional insertion site（条件付きの挿入位置）と呼ぶ（`mapInc` の `inc x`，`shapeNot` の `not b`）． |
| inference without insertion | 挿入なし型推論 | 入力式に挿入を行わずに型を求める．利用者が明示した `tensorMap` は使える．通常の Hindley–Milner 型推論とは区別する． |
| inference with automatic insertion | 自動挿入型推論 | 挿入を許し，型と実行する式を求める．必ず何かを挿入するという意味ではない． |
| combined inference | 統合型推論 | 挿入なし型推論と自動挿入型推論の扱いを合わせた利用者向けの処理．テンソル型の位置から決まる挿入を認め，それ以外では入力全体の挿入なし型付けを保つ．論文では使わず，type-tensor-mech の文書で使う．Lean の現行の入口は `Conditional.Symbolic.Source.infer`． |
| lifting | 持ち上げ | スカラーを要する入力にテンソルを渡すとき，関数を各成分に適用すること．`tensorMap`・`tensorMap2` の挿入で実現する．テンソル全体を受け取れる引数の値は共有する． |
| outer lifting | 外側の持ち上げ | 適用する関数全体を持ち上げること．例えば関数のテンソルを `map` に渡すと，各成分の関数について一度ずつ `map` を呼ぶ． |
| function argument | 引数として渡す関数 | 別の関数に引数として渡す関数（`foldl (+) 0 xs` の `(+)`）．初出でこう書き，二度目から「渡す関数」と書く． |
| received function | 受け取った関数 | 仮引数として受け取るか，パターンでフィールドから取り出して束縛した関数．一回の呼出しで型と変換を一つに決め，転送，格納と取り出し，再帰を通じて共有する． |
| conversion of a function argument | 渡す関数の変換 | 具体化した入力と結果が要求に合うように必要なら関数全体を包み，要求された関数型に合わせること．入力と結果を照合し，受け取り側や渡す関数の本体を調べ直さない．関数を渡す時点で一度だけ行い，受け取った関数を使う位置ごとには行わない．定義に保存した指数の具体化とは区別する． |
| wrap | 包む | 渡す関数の変換で，関数 `f` を `\t -> tensorMap f t` の形の関数にすること．関数式は一度だけ評価して束縛し，包んだ関数でその値を共有する． |
| rank-0 inclusion | 階数 0 の包含 | スカラー型 κ の値を，値も式も変えずに `κ^1` 型の値（階数 0 のテンソル）として扱うこと．関数の入力にも使い，`κ^1 -> b` の関数を `κ -> b` としてそのまま渡せる．入力側では包含の向きが逆になる（反変性）． |
| generated expression | 生成した式 | 挿入の結果として実行する式．「項」とは書かない．挿入の前後を対比するときは「挿入前の式」「挿入後の式」と書いてよい． |
| scalar function / tensor function | スカラー関数／テンソル関数 | スカラー関数は整数などの個々の成分の値を受け取り，テンソルへの適用では持ち上げる．テンソル関数はテンソル全体を受け取る．型と変換の決定後の仮引数型で区別する．積 `.` は一つのテンソル入力の型と本体を持ち，スカラーは階数 0 として受け取る． |
| parameter list | 引数列 | 定義の型を推論した時点で結果側に連続する矢印の入力．結果の型変数を後から関数型に具体化して現れる入力は，別の列に属する． |
| direct parameter | 直接の仮引数 | 関数自身の仮引数．その値と，その値から計算した結果の使い方から型を決める．分岐の条件など一つの値を要求する使い方があれば，テンソル全体も受け取る使い方に優先する． |
| field | フィールド | データ値の構成要素（リストの要素など）．パターンでフィールドから取り出した変数には，直接の仮引数と異なり，通常の型とテンソル型の両方を調べる． |
| conditional tensor type | 条件付きテンソル型 | `T^p` は `p=0` なら `T`，`p=1` なら成分型が `T` のテンソル型 `T^1` である．型変数 `a` は外側の指数が 0 の型を表し，`a^0` と同じ意味を持つ．例えば `Integer` と `[Integer^1]` はどちらも `a` に代入できる．整数ベクトルは `a^p` で `a = Integer`，`p = 1` と表す． |
| exponent | 指数 | 条件付きテンソル型 `T^p` の `p`．値は 0 か 1 で，論理和 `p∨q`，論理積 `p∧q`，否定 `¬p` も指数に使える．型スキームで量化する変数を exponent variable（指数変数）と呼ぶ． |
| outer exponent | 外側の指数 | 型の一番外側に付く指数．`[Integer^p]^q` では `q` を指す．指数のない型の外側の指数は 0 である． |
| scalar input | スカラー入力 | 指数の値を決めた後で，外側の指数が 0 の入力の型（`Integer`，`[a]`，関数型など）．テンソルを渡すには持ち上げが要る．外側の指数が 1 の入力はテンソル全体を受け取る． |
| whole tensor | テンソル全体 | 成分ごとに分けず，一つの値として扱うテンソル．`T^1` と明記された入力や `^p` の付いた入力がテンソルをそのまま受け取ることを，「テンソルを全体として受け取る」（receive a tensor whole）と書く． |
| tensor requirement | テンソルの要求 | 受け取る位置が `T^1` であること．階数 0 の包含で `T` を渡せるため，供給する式の指数は 1 に固定しない．例えば `data Whole := Whole Integer^1` の下で `\x -> Whole (x+1)` は `Integer^p -> Whole` となる． |
| conversion constraint | 変換条件 | 渡す関数の元の型から，受け取り側の型へ許可された変換で合わせられるという条件．入力と結果を照合し，同じ関数の使用は型と値を共有する． |
| dictionary passing | 辞書渡し | 型と指数に応じた適用操作をまとめた内部の値（dictionary，辞書）を，隠れた引数として共有本体に渡す生成方法．辞書の操作を置くのは，定義済みの関数を条件付きテンソル型の値に適用する位置と，定義済みの関数を高階関数へ渡す位置である．受け取った関数の適用には置かない． |
| shared body | 共有本体 | 一度型付けした定義から生成する本体．型と指数の具体化を変えても同じものを使い，渡す辞書だけを変える． |
| specialization | 特殊化 | 既知の辞書を経由する呼出しをその操作に置き換え，不要になった辞書引数を取り除く最適化．受理にも実行にも必須ではない． |
| signature | 署名 | 関数名に付けて示す型．条件付き型やクラス制約を含むことがある．例えば `inc : Integer^p -> Integer^p`，`tensorShape : a^p -> [Integer]`，`(==) : {Eq a^p} a^p -> a^p -> Bool`． |

### 9.2 型付け規則と導出

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| declarative typing rules | 宣言的な型付け規則 | 型推論の手続きを参照せずに，式にどの型と挿入を認めるかを定める規則．論文 1 の宣言的型付け（§2）と同じ語を使い，「独立した規則」とは書かない． |
| source typing / core typing | ソースの型付け／コアの型付け | ソースの型付けは，挿入を認める位置を定める宣言的な型付け規則．コアの型付けは，`tensorMap` が明示された式（挿入前後の式）と実行時の値の型付け Γ ⊢ e : τ．論文では使わず，type-tensor-mech の文書で使う． |
| typing / derivation | 型付け／導出 | 一つの式への型と挿入の与え方．例で説明する節では「型付け」，規則の節では「導出」と書く．一つの式に複数ありうる． |
| candidate | 候補 | 選択の対象になるもの．型付けの候補，挿入位置の候補，インスタンスの候補など，何を選ぶかを明記する． |
| defined function expression | 定義済みの関数の式 | 型スキームを持つ名前を具体化したもの，ラムダ式，それらに引数列の途中まで引数を渡した式．写像を挿入できるのはこの式の出現だけである．受け取った関数，分岐で選んだ関数，引数列を使い切った適用が返した関数は含まない． |
| value form | 値の形 | 束縛の右辺のうち，一般化する形．ラムダ式，定数，型スキームを持つ名前と，定義の先頭に並ぶラムダ式の数より少ない個数の引数を渡した部分適用を指す．組み込みの関数と利用者の定義を区別しない． |
| position where a value is used whole | 全体として使う位置 | 渡した値を成分に分けずに受け取る位置．指数を明記した入力，テンソル型のインスタンスを持つクラスのメソッドの入力，テンソル構築式の成分と添字を付ける対象，仮引数がスカラーの場合にも写像を使う適用の入力の四種類．直接の仮引数がテンソルを受け取れるかをこの位置の有無で決める．規則は [宣言的な型付け規則](design/tensor-typing-rules.md) の §6． |
| value derived from a parameter | 仮引数に由来する値 | 仮引数の値，それを成分ごとに渡した写像の結果，それらを束縛，分岐での選択，データへの格納と取り出し，型変数の入力を通した受け渡しで得た値． |
| core language | コア言語 | 型推論と実行の規則を定めるために，論文で扱う言語．関数に引数の値を渡す値呼びを用いる． |
| instance head | インスタンス頭部 | インスタンス宣言で，クラス名とその実装を選ぶ型を記した部分．`instance {Eq a^0} Eq (a^1)` では `Eq (a^1)` を指す． |
| visible type | 外から見える型 | 辞書を渡す隠れた引数を除いた入出力の型．`{Eq a^p} a^p -> a^p -> Bool` では `a -> a -> Bool` を指す． |
| parameter annotation | 仮引数の型注釈 | 定義の見出しやラムダ式で，推論後の入力型に対して検査する型．推論した入力の指数と，クラス制約が許す指数の組合せを保つ． |
| type scheme | 型スキーム | 使用ごとに具体化できる型変数と指数変数を量化した型．制約として型の等式・包含・変換条件を保持する．`let` で，環境と共有しない変数を量化することを generalization（一般化）と呼ぶ． |
| admissible instantiation | 許される具体化 | 型スキームの型変数への型の割当てと，指数の割当て・記録した位置での変換の選択との組のうち，スキームの制約，共有，選択の条件を満たすもの． |
| principal scheme | 主要な型スキーム | 許される具体化と，その後の値を変えない包含によって，認められる型をすべて表す型スキーム． |
| inferred type | 推論した型 | 型推論が返す型．日本語では「推論型」とも書く．「報告型」「報告する」とは書かない． |
| parameter of tensor type | テンソル型の仮引数 | 型が `T^1` に決まっている仮引数（`data Whole := Whole Integer^1` の構築子 `Whole` の引数など）． |
| tensor-typed position | テンソル型の位置 | `T^1` 型の仮引数，テンソル構築式の成分，添字参照の対象など，テンソル型を要求する位置．包含で渡せる場合は供給側の型を保つ． |
| proof goal | 証明目標 | 論文が，証明すべき性質として述べる言明．証明済みの定理とは区別する． |
| type soundness | 型の健全性 | 受理したプログラムの実行が，演算に誤った型の値を渡したために失敗しないこと．形状と添字は実行時の情報なので，規定された形状エラー，添字エラー，階数の検査エラーは起こりうる． |
| first-order insertion | 一階の挿入 | ソースの構成子を保ち，関数引数を新たなラムダ式で包まずに，適用の周囲へ成分ごとの演算だけを加える挿入． |

### 9.3 適用

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| application chain | 連続適用 | 関数に引数を続けて適用した式 f e₁ … eₙ で，外側にさらに適用が続かないもの．スカラー仮引数への持ち上げは，全体の制約を解いて決める．高階関数の本体内の仮引数の各適用に，独立した挿入を選ぶ単位ではない．spine とは書かない． |
| partial application | 部分適用 | 一部の引数を渡し，残りの引数を受け取る関数を返すこと．残る制約と引数列の区切りを保持し，適用の括り方で挿入の判断を変えない． |
| alias | 別名 | `let y = x in …` のように，既存の値に付けた別の名前．元の値の型と指数の共有関係を保つ．一般化した指数は別名の使用ごとに具体化する． |

### 9.4 テンソルの式，操作，添字，評価

| 英語 | 日本語 | 意味・注意 |
| --- | --- | --- |
| tensor construction | テンソル構築式 | 成分となる式を並べてテンソルを作る式．Egison の `[e1,...,ek]` はリストを表す．初出で記法を説明する．literal／リテラルとだけ書かない．操作を指すときは「テンソル構築」と書く． |
| `tensorMap` / `tensorMap2` | 操作名をそのまま使う | テンソルのスカラー成分ごとに関数を適用する操作と，その二引数版．プログラマが書いた呼び出しと挿入した呼び出しを区別する場合も，操作名を述べる． |
| map / apply componentwise | 写像／成分ごとに適用する | 関数を各成分に適用して結果を組み立てること．「写像を挿入する」は `tensorMap` や `tensorMap2` の呼出しを補うこと．リストに対する関数名 `map` と区別する． |
| `Integer` | 整数型 | テンソル論文の数値型．任意精度の整数に対する加算・減算・乗算を扱う．Leanでは `Int` で表す． |
| rank | 階数 | テンソルの軸の本数．スカラーは 0，ベクトルは 1，行列は 2 である．型には含めず，実行時の情報とする． |
| index reduction | 添字簡約 | スカラー関数をテンソルに適用するとき，その関数を成分の演算に使ってテンソル積を取り，結果に同じ名前の添字があればその添字について対角成分を取る規則． |
| contraction | 縮約 | 上下両方の印が付いた軸に沿って切り出した値をまとめる操作．`contract` は切り出した値をリストで返し，`contractWith f` はそれらを左から順に `f` でまとめる． |
| symbolic index | シンボリックな添字 | 軸に付ける名前と，上付き・下付き・上下両方の印の組．添字を指して「ラベル」「軸ラベル」「シンボル」とは書かない． |
| numeric index | 数値添字 | テンソルの一つの軸に沿って成分を選ぶ番号．ソースの添字は1から数える．シンボリックな添字は軸に名前を付ける．数値添字にも上下の印を付けられるが，成分選択はその印によらない．幾何学の座標とは区別する．論文では使わず，type-tensor-mech の文書で使う． |
| index tuple | 添字の組 | 各軸における整数の位置を並べたもの．配列の内部表現では0から数えることを明記する． |
| index completion | 添字補完 | 省略した添字に名前を補うこと．ordinary completion（通常の補完）は対応する位置で名前を共有し，disjoint completion（非共有補完）は互いに異なる名前を与える．type-tensor-mech の文書は前者を「一様補完」と書く．「補完」はこの意味だけに使う． |
| typing of evaluation results | 評価結果の型付け | 値呼びの大ステップ意味論で，$e : t$ かつ $e \Downarrow v$ ならば $v : t$ となる性質．結果は値または定義済みの実行時エラー．大ステップ評価の結果についての保証であり，小ステップの型保存・進行性とは区別する．論文では使わず，type-tensor-mech の文書で使う． |
| termination, array bounds, and fresh index names | 停止性，配列参照の範囲，添字名の衝突回避 | 添字処理の実装についての個別の保証を述べる．階数や数値添字の範囲を型で管理する保証と混同しない．「安全性」とだけ書かない． |
| shape error | 形状エラー | 軸長や添字列が合わないテンソルの構築・演算が返す実行時エラー． |
