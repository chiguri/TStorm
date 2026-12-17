# TStorm parser

TStormの構文を検査するOCaml実装です。WCTP2026論文
`../PaperRepo/WCTP2026/WCTP2026.tex` の構文図とプログラム例を出発点にしています。
時間の単位は **整数のミリ秒 (`ms`) のみ** です。

## ビルド・検査

OCaml 4.13以降とDune 3.0以降を使用します。追加のOCamlライブラリは不要です。
WSLでこのディレクトリに移動して実行してください。

```sh
dune build
dune runtest
python3 -m unittest discover -s test -p '*_test.py'
dune exec bin/main.exe -- examples/indicator.tstorm examples/water_alarm.tstorm
dune exec bin/main.exe -- your_program.tstorm
```

WindowsのPowerShellからは、例えば以下を実行できます。

```powershell
wsl.exe --exec sh -lc 'dune runtest'
wsl.exe --exec sh -lc 'dune exec bin/main.exe -- examples/indicator.tstorm'
```

標準入力を検査する場合はファイル名に `-` を指定します。
成功時の終了コードは0、構文エラー・ファイル読み込みエラー時は1、引数不足時は2です。
複数ファイルのうち一つが失敗しても、残りのファイルも検査します。
エラーは `ファイル名:行:列: メッセージ` の形式で標準エラーに表示します。

## 論文のプログラム例を検査する

`examples/` には、論文のTStorm例をミリ秒へ換算し、入出力に利用可能時刻を付けたコードを置いています。
論文から元の例を取り出すには、Python 3で次のコマンドを実行します。

```sh
python3 tools/extract_listings.py ../PaperRepo/WCTP2026/WCTP2026.tex --seconds-to-ms --skip-first-listing
```

抽出器は `lstlisting` を掲載順に連結します。途中の `node diff` のような断片は
直前のモジュールに続きます。`--skip-first-listing` で、入出力宣言に周期を書く冒頭のTEFRP例を飛ばします。
元のTStorm例を現在のパーサで検査するには、各入出力に利用可能時刻を追記します。
論文の秒表記は `--seconds-to-ms` を指定した場合だけ整数ミリ秒へ換算します。
構文解析器自体は `s` や `us` を受理しません。原稿ファイルは変更しません。
エラーの行番号は元のTeXと一致します。単位換算した行の列番号は換算後のものです。
抽出器は、この論文の単純な `lstlisting` 環境を対象とし、TeXマクロの展開は行いません。

## 実装範囲と構文の選択

- モジュール、入出力、`init`、状態、`shared node`、`newnode`、`switch:`。
- 単発・周期タイミング、`or`、`and`、`but not(...)`、タイミングの括弧。
- 整数、`True` / `False`、変数、`@last`、`@retain`、条件式、算術・比較・論理演算。
- `#` から行末までのコメント、LF / CRLF、構文木のソース位置。

論文には構文図と例の差異があるため、以下を採用しています。

| 項目 | 採用した構文 |
| --- | --- |
| 初期状態 | 状態を含むモジュールでは入出力宣言の後に `init ID` が必須。同じモジュール内の状態名を指定。状態を含まないモジュールでは禁止 |
| モジュール利用 | 例の `newnode (a, b) = module_name(x, y)`。引数は変数名のみ |
| 更新規則の区切り | 図の `;` を省略可能にし、例の記法も受理 |
| モジュール直下の定義 | 状態宣言の後にも `node` 等を許可（`diff` の例に対応） |
| 時間単位 | `ms` のみ。非負整数を字句として保持 |
| 型 | 型名一つ（`Int`、`Bool` など）。型の妥当性は未検査 |
| 入出力の利用可能時刻 | `in sensor { 10ms } : Int` や `out level { 20ms } : Int` のように、各入出力に整数ミリ秒の時刻を一つ指定する |
| 式 | 図の `...` を、例で必要な条件式と一般的な演算子に具体化 |

正確な文法と演算子の優先順位は [docs/syntax.ebnf](docs/syntax.ebnf) を参照してください。
`or` はタイミングの和、式の論理和は `||`、論理積は `&&` です。

入出力宣言の時刻は、モジュールの時計でその時刻以降に値を参照できるという契約を表します。
入力では呼び出し側への要求、出力ではモジュール側からの保証です。
値の読み取りや更新を予定する時刻は `node` の更新規則に書きます。
入出力への直接の `@last` 参照は原則として許可しない方針です。
利用可能時刻の契約と `@last` の参照先の検査は、名前解決と時間解析の段階で行います。

構文検査に加えて、`init` の必須・禁止と、指定された初期状態が同じモジュール内に
存在することを検査します。`newnode` によるモジュール利用は、そのモジュール自身の
状態宣言には数えません。
それ以外の名前解決、型検査、出力ノードの定義漏れ、循環参照、`@last` の初期化、
時間制約、状態遷移の意味、実行処理はまだ検査・実装しません。

## 構成

- `lib/ast.ml`: ソース位置付き抽象構文木。整数値は桁数に依存せず文字列で保持。
- `lib/lexer.ml`: 字句解析。
- `lib/parser.ml`: 再帰下降構文解析。式は優先順位に従って解析。
- `lib/diagnostic.ml`: ファイル名・行・列を含む診断。
- `bin/main.ml`: 構文検査コマンド。
- `test/parser_test.ml`: 正常系、優先順位、異常系、診断位置のテスト。

ライブラリの入口は `Tstorm.Parser.parse_string ?filename source` です。
`(Tstorm.Ast.program, Tstorm.Diagnostic.t) result` を返します。
