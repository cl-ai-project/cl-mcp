# カバレッジ計測の適用範囲

`docs/coverage-summary.md` の数値を読む前にこれを読むこと。
**カバレッジ 0% は「未テスト」を意味しない。**

## 現在の計測手順

リポジトリのルートで `./scripts/coverage.ros --smoke` を実行すると、計装用の
キャッシュを空にして `src/utils/strings.lisp` をコンパイルし、ロード後に
`sb-cover:reset-coverage` を呼ぶ。そこから ASDF を再び呼ばずに
`ensure-trailing-newline` を直接実行し、各段階で次のカウントを検証する。

| 段階 | 式 | 分岐 |
|---|---|---|
| リセット直後 | 0/21 | 0/4 |
| 空文字列と `"x"` を渡した後 | 18/21 | 3/4 |
| さらに改行だけの文字列を渡した後 | 18/21 | 4/4 |

`./scripts/coverage.ros` は常に full tier を計測する。通常は Coalton のテストを
含めない。`CL_MCP_TEST_COALTON=1` のときは `tests.lisp` と同じ選択処理で
追加する。テストのロード後に上と同じ検算を行い、**Rove 実行の直前にもう一度
リセット**して初回のロードと検算の実行を除く。Rove やテスト自身がその後に
システムを再ロードすると、定義フォームも計上される場合がある。
例えば ASDF 3.3.7.4 では、直接呼び出しが 18/21 でも Rove 実行後は 21/21 になり得る。
そのため検算とテスト実行後の集計を分け、集計時にも実際のテストが全 4 分岐を
通っていることを確認する。

同じ FASL を再ロードすると、SB-COVER はそのファイルの記録を置き換える。
古いコードが GC で回収されると、前のスイートで実行した分も失われる。
これを防ぐため、スイートの終了ごとに前回の記録をソース位置で復元し、
現在のコードに残る実行記録と合わせて保存する。1 つのスイートの実行中に
ロードし直して古いコードが回収された場合は、保存前の実行を取りこぼし得る。
ソース位置の警告が出た行では HTML の色だけで実行の有無を決めないこと。

通常構成の `coalton-provider-test` は Coalton 本体を必要としない。
サマリの「追加の Coalton テスト」は `CL_MCP_TEST_COALTON=1` で選ぶ分を指す。

テスト失敗、例外、ネストした実行によるスイート結果の欠落 (#524)、検算や集計の
失敗があれば非ゼロで終了する。計測前に列挙したソース一覧と集計行を照合し、
HTML の索引とソース数に対応する空でないページがあることも確認する。
Markdown と HTML は一時ディレクトリで生成し、
どちらも完成してから公開する。実際の環境、対象コミット、スイート数、任意の
システムのロード状態は `docs/coverage-summary.md` に記録する。

計測範囲は親プロセスだけである。同じプロセスのスレッド内での実行は含むが、
子プロセスだけが通ったコードは反映されない。子の結果を加えるには、同じソースの
同じ計測点を照合して和集合を取る必要があり、件数の単純な合計では重複が生じる。

## 過去の計測記録

以下は 2026 年 8 月と 10 月の調査結果である。ファイル数、分岐数、テスト数、
ロード時の挙動は当時のコードと計測手順に対応する。現在の数値は生成済みの
サマリを参照すること。

- 計測日: 2026-10-07（初回 2026-08-01。main への rebase 後に再計測した）
- 対象コミット: `a37a4fc` に process tier のスイートも回すようにした変更を
  加えた作業ツリーで計測し、その変更と結果を同じコミットに含めている
- SBCL: 2.5.0.roswell（初回は 2.5.8.roswell。`--smoke` の既知の答え `(18 21 4 4)` は
  どちらでも一致した）

## 分類

| 分類 | 意味 | 数値の読み方 |
|------|------|-------------|
| 親で実行 | 親プロセス内で動くのでカバレッジが正しく出る | そのまま信じてよい |
| ワーカー専用 | ワーカー子プロセス内でのみ動く。sb-cover は自プロセスしか見ない | 0% でも未テストとは限らない |
| 計測不能 | 計装されなかった、または計測実行から除外した | 除外理由を各行に書く |

**結論を先に書く**: 84 ファイルのうち計測不能は 0 件、ワーカー専用は `src/worker/main.lisp`
1 ファイルのみ。残り 83 ファイルは親で実行であり、そのまま信じてよい（ただし低い数字が
「定義系トップレベルフォームの影響」で説明できる場合は下記参照）。「ワーカー専用は
`src/worker/` 全体」という設計時の想定は、`src/worker/` 4 ファイル中 3 ファイル
（`handlers.lisp`/`server.lisp`/`init-hook.lisp`）について検証の結果否定された。根拠は
次節。

## `src/worker/` と `*-core` の判定根拠

設計時の想定は「ワーカー専用 = `src/worker/` 配下」だったが、これは検証対象としてこの
タスクに残されていた仮定であり、正しくなかった。`docs/coverage-summary.md` の実測値と
テストコードを突き合わせた結果は次の通り。

### `src/worker/` 配下 4 ファイルの実測値

| ファイル | 式カバレッジ | 判定 |
|---|---|---|
| `src/worker/main.lisp` | 44/267 (16.5%) | ワーカー専用 |
| `src/worker/handlers.lisp` | 361/451 (80.0%) | 親で実行 |
| `src/worker/server.lisp` | 361/425 (84.9%) | 親で実行 |
| `src/worker/init-hook.lisp` | 236/265 (89.1%) | 親で実行 |

`handlers.lisp`・`server.lisp`・`init-hook.lisp` は 0% どころか 80〜89% という高い値が
出ている。理由は `tests/worker-test.lisp` の `with-handler-server` マクロ（329〜357行目）
にある。このマクロは `bordeaux-threads:make-thread` で `start-accept-loop` を**計測対象
プロセスと同じ SBCL イメージ内のスレッド**として起動し、そこへ実 TCP ソケットで接続して
JSON-RPC をやり取りする。`sb-ext:run-program` によるプロセス起動は一切行っていない。
`tests/worker-init-hook-test.lisp`（199〜240行目）も同じ仕組みで検証している:
`bt:make-thread` でサーバーを計測プロセス内のスレッドとして起動し、実 TCP ソケット越しに
`worker/init-start`・`worker/init-status` という JSON-RPC メソッドを送って応答を確認して
いる（`handle-init-start`/`handle-init-status` という関数を直接呼んでいるわけではない。
その2関数名は `tests/` 配下のどこにも出現しない）。つまりこの 3 ファイルの本番での実行
場所（ワーカー子プロセス内）と、計測パイプラインがそのロジックを実際に踏む場所（計測
プロセス自身）が一致しており、sb-cover の「自プロセスしか見えない」制約に引っかからない。
数値は正しく出ている。

対照的に `src/worker/main.lisp` の `start`（180行目）と、それが呼ぶ `%try-start-swank`
（41行目）・`%install-signal-handlers`（120行目）・`%start-parent-watchdog`（133行目）は、
`tests/worker-test.lisp` 768行目の `worker-start-creates-server-and-handshakes` テスト
内、772〜773行目のコメントが明言する通り
「We cannot call start directly because it blocks in start-accept-loop」——実際に spawn
された子プロセスの中でしか実行できない。これは `tests/pool-startup-latency-test.lisp` や
`tests/pool-test.lisp` が `spawn-available-p` を確認した上で本物の SBCL 子プロセスを
起動して確認している e2e パスであり、そこで実行される `start` 以下のコードは計測プロセス
から見て完全に別プロセスなので sb-cover には映らない。`main.lisp` の 44/267 (16.5%) の
内訳は、`%output-handshake`・`%setup-project-root` のような**プロセス起動を伴わない
純粋関数**が `tests/worker-test.lisp`（728, 747, 760, 821, 1140行目）で親プロセス内から
直接ユニットテストされている分（`%get-pid` は単体では直接呼ばれないが、`%output-handshake`
が内部で呼ぶため間接的にカバーされる）であり、`start` 以下の本体（プロセス生存確認・
シグナルハンドラ・Swank 起動・接続受理ループ）は計測不能な設計上のワーカー専用コードと
して残る。0% ではなく 16.5% だからといって「一部しかテストされていない」と読むのは誤り
――純粋関数の部分は完全にテストされており、低い % は「ワーカー専用の本体コードが計測に
乗らない」ことをそのまま反映している。

### `*-core` 5 ファイルの実測値

`src/worker/handlers.lisp` は `repl-core`・`code-core`・`system-loader-core`・
`test-runner-core`・`macroexpand-core` への薄いディスパッチ層であり、これらは本番では
ワーカー子プロセス内でのみ呼ばれる実処理を担う。しかし実測値はいずれも高い。

| ファイル | 式カバレッジ | 直接呼び出しているテストの例 |
|---|---|---|
| `src/repl-core.lisp` | 448/520 (86.2%) | `repl-test.lisp` が `cl-mcp/src/repl-core::%repl-eval-with-timeout` を直接呼ぶ |
| `src/code-core.lisp` | 1640/1806 (90.8%) | `code-test.lisp` が `cl-mcp/src/code-core::%offset->line`・`%format-xref-caller` を直接呼ぶ |
| `src/system-loader-core.lisp` | 616/688 (89.5%) | `system-loader-test.lisp` が `%redefinition-warning-p`・`%decide-suppress-redefinition` 等を直接呼ぶ |
| `src/test-runner-core.lisp` | 2684/3339 (80.4%) | `test-runner-test.lisp` が `%ensure-system-loaded`・`%rove-purge-ghost-suites` 等を直接呼ぶ |
| `src/macroexpand-core.lisp` | 437/467 (93.6%) | `lisp-macroexpand-test.lisp` が `%parse-readtable-name` 等を直接呼ぶ |

いずれも「本番の呼び出し元はワーカー」だが「テストは `*-core` の関数をパッケージ修飾
シンボルで計測プロセス内から直接呼ぶ」ため、ワーカー経由の実行を待たずにロジック自体が
計測プロセスで実行されカバーされる。よって 5 ファイルとも親で実行に分類する。

**まとめ**: ワーカー専用として扱うべきなのは、実際に子プロセスの中でしか実行できない
コード（`src/worker/main.lisp` の起動・シグナル・監視ロジック）だけであり、
「ワーカーが最終的に呼ぶ処理を書いたファイル」という基準では分類できない
（`handlers.lisp`/`server.lisp`/`init-hook.lisp`/`*-core` 5 ファイルはこの基準だと
誤ってワーカー専用に分類されてしまう）。

## 定義系トップレベルフォームの影響

`defpackage`・`in-package`・`declaim`・`defvar`・`defparameter`・`defclass`・
`define-condition`・`defstruct` は、そのファイルが計測プロセス内でコンパイルされる限り
**実行済みとして計上されない**（`scripts/coverage.ros` の `run-full`/`run-smoke` docstring
より）。`defun` の外側フォーム自身はロード時に関数を定義する副作用として実行済み扱いに
なる（Task 3 の検算で確認済み）が、上記 8 種はそうならない。src 全体で約 323 フォーム、
全 23,915 式の約 1.35% にあたり（2026-08-01 の 59 ファイルでの集計。再計測では数え直していない）、ファイルが小さいほど比率として支配的になる。

これは「計測パイプラインが壊れている」ことを意味しない。**この分類表のすべての行の
数字はこの影響を差し引いてから読む必要がある**、というのがこの節を置く理由である。

### 具体例1: 影響がほぼ全てを占める行（`src/core.lisp`・`src/state.lisp`）

`src/core.lisp`（2/6, 33.3%）は6式のうち `defpackage`・`in-package`・`defparameter
+server-version+`・`declaim (ftype ...)` の4式が定義系フォームで計上対象外になり、
残る2式（`defun version` の外側フォームと、その本体である `+server-version+` という
1式）は `version` が呼ばれるたびに実行されてカバー済みになる。**関数の実体は 2/2 =
100% カバーされている**。33.3% という数字だけを見て「未テスト」と判断するのは誤りで、
分母 6 のうち 4 が最初から計上不可能な定義系フォームであることが原因である。

`src/state.lisp`（2/6, 33.3%）も同型: `defpackage`・`in-package`・`defclass
server-state`・`defvar *current-session-id*` の4式が定義系フォームで計上対象外、
残る2式（`defun make-state` の外側フォームと本体 `(make-instance 'server-state)`）は
テストで呼ばれておりカバー済み。

`src/tools/all.lisp`（0/2, 0.0%）はさらに極端で、ファイルの中身が `defpackage` と
`in-package` の2式のみ。ファイル自身のコメントが「This package intentionally has no
code」と明記する通りロード専用モジュールであり、0/2 は定義系フォーム2つがそのまま
計上対象外になった結果そのもので、テスト不足の兆候ではない。

`src/project-scaffold-templates.lisp`（0/11, 0.0%）も同様: `defpackage`・
`in-package` と、テンプレート文字列を保持する9個の `defparameter`
（`*asd-template-rove*` ほか）で計11式、全式が定義系フォーム。ロジックを一切含まない
静的データファイルであり、0/11 は未テストではなく計上対象がそもそも無いことを示す。

`src/yason-compat.lisp`（0/17, 0.0%、分岐 0/2）は yason 0.7.x を 0.8 に合わせる互換
シムで、計測環境の yason は 0.8.3 である。`defvar yason:true`/`yason:false` は 0.8 が
既に束縛しているので何もせず、`unless (find-method ...)` の中の `defmethod` も 0.8 が
同じメソッドを持つので評価されない。分岐 0/2 はこの `unless` が計測プロセスでは
定義を飛ばす側にしか進まないことを表す。`tests/yason-compat-test.lisp` は yason の版に
よらず結果の振る舞い（`yason:true`/`false` の値、`:null` の符号化、`:null` 用メソッドが
ちょうど 1 つであること）を確かめているので、0% はテスト不足ではなく、0.7.x でしか
通らない経路が計測環境に存在しないことを示す。

`src/utils/request-debugger-boundary-protocol.lisp`（19/34, 55.9%）は `declaim`・
`defvar`・`defstruct`・`defgeneric` の宣言が大半を占め、関数本体は
`request-debugger-capture-options` の 1 つだけである。率の低さは主にこの比率による
（未カバーの式を 1 つずつは突き合わせていない）。

### 具体例2: 影響で説明できない行（`src/system-loader.lisp`）

`src/system-loader.lisp`（1/38, 2.6%）は、これと混同してはならない対照例である。
38式のうち定義系（`defpackage`・`in-package`）は2式のみで、残り36式は
`define-tool` マクロが展開する `load-system` ツール本体（引数検証、
`with-proxy-dispatch` によるワーカーへのRPC呼び出し）である。定義系フォームの影響を
すべて差し引いても 1/36 しか実行されておらず、これは定義系フォームの効果ではなく、
統合テストが薄いことによる**正味のテスト不足**である。Task 3 の 0% 検算の結論（下記）
とも整合する: sb-cover は「フォームが存在するだけ」では ok にせず「実行されたか」を
見ているので、定義系でない36式のうち35式が未実行なら、それはそのまま実行されて
いないということ。

**remedy に関する注意**: この不足を埋める手段は「実プロセス経由のワーカーに接続した
状態で通す統合テスト」では**ない**。`with-proxy-dispatch`（`src/proxy.lisp:109-112`）は
`` `(if *use-worker-pool* (result ,id (proxy-to-worker ,id ,method ,params-form :preserve-json-types t)) (progn ,@inline-body)) ``
に展開される。ワーカーに実際に接続したテストは `*use-worker-pool*` が非NILの分岐、
すなわち `proxy-to-worker` を通るので、計測されていない35式（ツール本体そのものの
ロジック）はワーカー側プロセスで実行され、計測プロセスからは見えないままである。
数字を動かすのは、`*use-worker-pool*` を NIL に束縛した状態で計測プロセス内から
`load-system` ツールを呼ぶ、**プロセス内呼び出し**である。

## `src/lisp-read-file.lisp` の計測アーティファクト（自己再ロードによる計装解除）

`src/lisp-read-file.lisp` は 55/1188 (4.6%)、分岐 10/166 (6.0%) と、`src/tools/all.lisp`
（ロード専用モジュール）や `src/project-scaffold-templates.lisp`（静的データファイル）を
除けば表全体で最も低い部類に入る。**この数字はテストが薄いことを意味しない。**
`tests/lisp-read-file-test.lisp` はこのファイルに対して最も手厚いテストの一つ
（`deftest` 56個。`grep -c '^(deftest' tests/lisp-read-file-test.lisp` で実測）であり、
collapsed/rawモード、name_pattern/content_pattern の
組み合わせ、offset/limitの境界値とページネーション、コメントコンテキスト、メソッド
修飾子、パッケージローカルニックネーム、カスタムreadtable（自動検出含む）、`#.`
read-eval無効化のセキュリティテスト、不正な正規表現の検証、空パスの検証、括弧
不整合時の親切なエラー、バッククォート/カンマのレンダリングとラウンドトリップまで、
ほぼ全機能を網羅している。

**原因**: `tests/lisp-read-file-test.lisp` の `source-pprint-dispatch-is-rebuilt-on-reload`
（`deftest` 自体は960行目）が、テストスイート実行の**途中**で、1005行目にある

```lisp
(load (asdf:system-relative-pathname "cl-mcp" "src/lisp-read-file.lisp"))
```

を実行している。`*SOURCE-PPRINT-DISPATCH*` が `DEFVAR` ではなく `DEFPARAMETER` で
あることを検証するには実際のファイル再ロードが要る、というのがテスト自身のコメントが
説明する理由である（`rove cl-mcp.asd` は `ASDF:OPERATE` のネスト内で `:force t` を
許さないため、`(asdf:load-system ... :force t)` ではなく生の `LOAD` を使わざるを得ない、
という制約も明記されている）。`tests/` 全体を `\(load\s+\(asdf:system-relative-pathname`
で検索した結果、測定対象の `src/*.lisp` を実行中に生 `LOAD` で再ロードしているのはこの
1箇所のみ（他に `\(load\s` でヒットする2件は `/tmp` の一時ファイルや合成faslのロードで、
測定対象外）。

`scripts/coverage.ros` の `run-full` はテスト実行**前**に計装を明示的にOFFへ戻す
（`cl-mcp` を計装ありでコンパイルした後、`(proclaim '(optimize (sb-cover:store-coverage-data 0)))`
を実行してから `cl-mcp/tests` をロードし `rove:run` する）。したがって上記の `LOAD` は
テスト実行フェーズ、すなわち計装が既にOFFの区間で走る。この再ロードにより
`src/lisp-read-file.lisp` の全関数（`lisp-read-file` 本体、`%format-lisp-form`、
`%collapse-def-form`、`%form->string`、両方のpprintディスパッチテーブル構築など）が
非計装のコードに置き換わり、**それ以降どのテストが何回それらを呼んでも sb-cover には
一切記録されなくなる**。55/1188 という数字は、この `LOAD` が走るまでに実行された分だけが
残った結果である。

**結論**: `docs/coverage-summary.md` の 4.6% を根拠に「`lisp-read-file` がほとんど
テストされていない」と読んではならない。実態は56個の `deftest` が機能のほぼ全体を
網羅している。低い数字は計測パイプライン側の見落とし（アーティファクト）であり、
正味のテスト不足を示す `src/system-loader.lisp`（1/38, 2.6%。上記「定義系トップレベル
フォームの影響」参照）とは性質が異なるので混同しないこと。

対策候補（本タスクの範囲外、記録のみ）: `source-pprint-dispatch-is-rebuilt-on-reload`
の `LOAD` 呼び出しの前後で `(proclaim '(optimize sb-cover:store-coverage-data))` を
保存・復元する、あるいは `scripts/coverage.ros` 側でこのテストだけ別プロセスに切り出す。

## `sb-cover` のソース位置警告があるファイル

以下の7ファイルはレポート生成時に `Error finding source location for source path ...`
という警告を出す: `src/frame-inspector.lisp`・`src/inspect.lisp`・
`src/project-scaffold-core.lisp`・`src/test-runner-core.lisp`・
`src/tools/define-tool.lisp`・`src/utils/lenient-read.lisp`・
`src/utils/request-debugger-boundary.lisp`。

`docs/coverage-summary.md` の集計値（式ok/式all/分岐ok/分岐all）は `sb-cover::report-file`
の返り値をそのまま使っており、HTMLへの行単位描画とは別経路で計算されるため、この警告は
**集計値そのものの正しさには影響しない**（実際この7ファイルの集計値はいずれも73%〜
99%の妥当な値になっている）。影響を受けるのは `coverage/html/` 以下でどの行が赤いかを
目視確認する用途であり、この7ファイルに限っては行単位のHTML着色を根拠に「このファイルの
どこが未テストか」を特定する際の信頼性が他のファイルより低い。集計%だけを見る分には
問題ない。

## ファイル別

| ファイル | 分類 | 理由 |
|---|---|---|
| src/asdf-tools.lisp | 親で実行 | 親プロセス内で動く |
| src/clgrep.lisp | 親で実行 | 親プロセス内で動く |
| src/clhs.lisp | 親で実行 | 親プロセス内で動く |
| src/clos-core.lisp | 親で実行 | 計測プロセス内で実行されており数値(1173/1254, 93.5%)はそのまま読める |
| src/clos-verify-core.lisp | 親で実行 | 計測プロセス内で実行されており数値(907/1045, 86.8%)はそのまま読める |
| src/clos.lisp | 親で実行 | 計測プロセス内で実行されており数値(31/49, 63.3%)はそのまま読める |
| src/code-core.lisp | 親で実行 | 本番はワーカー内の code-find/code-describe/code-find-references 実処理だが、code-test.lisp が %offset->line・%format-xref-caller を計測プロセス内から直接呼び出しており、数値(1640/1806, 90.8%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/code-refs-core.lisp | 親で実行 | 計測プロセス内で実行されており数値(1198/1237, 96.8%)はそのまま読める |
| src/code-refs-scan.lisp | 親で実行 | 計測プロセス内で実行されており数値(1743/1832, 95.1%)はそのまま読める |
| src/code.lisp | 親で実行 | 親プロセス内で動く。define-tool ラッパー本体で、実処理は code-core.lisp に分離されている |
| src/core.lisp | 親で実行 | 6式中4式(defpackage/in-package/defparameter/declaim)が定義系トップレベルフォームで計上対象外。残り2式(defun version とその本体)は呼ばれる度にカバーされ実質100%。33.3%は未テストではない。詳細は「定義系トップレベルフォームの影響」参照 |
| src/cst.lisp | 親で実行 | 親プロセス内で動く |
| src/debugger-preview.lisp | 親で実行 | 計測プロセス内で実行されており数値(322/400, 80.5%)はそのまま読める |
| src/frame-inspector.lisp | 親で実行 | 親プロセス内で動く。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/fs.lisp | 親で実行 | 親プロセス内で動く |
| src/http.lisp | 親で実行 | 親プロセス内で動く |
| src/inspect.lisp | 親で実行 | 親プロセス内で動く。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/lisp-edit-form-core.lisp | 親で実行 | 親プロセス内で動く |
| src/lisp-edit-form.lisp | 親で実行 | 親プロセス内で動く |
| src/lisp-macroexpand.lisp | 親で実行 | 親プロセス内で動く |
| src/lisp-patch-form.lisp | 親で実行 | 親プロセス内で動く |
| src/lisp-read-file.lisp | 親で実行 | 親プロセス内で動くが、55/1188 (4.6%) という数字は計測アーティファクト。`tests/lisp-read-file-test.lisp` の `source-pprint-dispatch-is-rebuilt-on-reload` が計装OFF区間で自身をLOADし直すため、以後の実行が記録されない。実際のテストは56 deftestと厚い。詳細は「`src/lisp-read-file.lisp` の計測アーティファクト」参照 |
| src/log.lisp | 親で実行 | 親プロセス内で動く |
| src/macroexpand-core.lisp | 親で実行 | 本番はワーカー内の lisp-macroexpand 実処理だが、lisp-macroexpand-test.lisp が %parse-readtable-name 等を計測プロセス内から直接呼び出しており、数値(437/467, 93.6%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/object-registry.lisp | 親で実行 | 親プロセス内で動く |
| src/package-context.lisp | 親で実行 | 親プロセス内で動く |
| src/paren-diagnostics.lisp | 親で実行 | 計測プロセス内で実行されており数値(2269/2337, 97.1%)はそのまま読める |
| src/parinfer.lisp | 親で実行 | 親プロセス内で動く |
| src/pool.lisp | 親で実行 | 親プロセス内で動く。ワーカーの生成・監視自体は親プロセスの責務 |
| src/project-root.lisp | 親で実行 | 親プロセス内で動く |
| src/project-scaffold-core.lisp | 親で実行 | 親プロセス内で動く。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/project-scaffold-templates.lisp | 親で実行 | 11式全て(defpackage/in-package/defparameter×9)が定義系トップレベルフォーム。テンプレート文字列を保持するだけのデータファイルでロジックを含まないため、0/11は未テストの兆候ではない。詳細は「定義系トップレベルフォームの影響」参照 |
| src/project-scaffold.lisp | 親で実行 | 親プロセス内で動く |
| src/protocol.lisp | 親で実行 | 親プロセス内で動く |
| src/proxy.lisp | 親で実行 | 親プロセス内で動く |
| src/repl-core.lisp | 親で実行 | 本番はワーカー内の repl-eval 実処理だが、repl-test.lisp が %repl-eval-with-timeout を計測プロセス内から直接呼び出しており、数値(448/520, 86.2%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/repl.lisp | 親で実行 | 親プロセス内で動く |
| src/request-lifecycle.lisp | 親で実行 | 計測プロセス内で実行されており数値(86/119, 72.3%)はそのまま読める |
| src/reset-events.lisp | 親で実行 | 計測プロセス内で実行されており数値(107/139, 77.0%)はそのまま読める |
| src/run.lisp | 親で実行 | 親プロセス内で動く |
| src/server-instructions.lisp | 親で実行 | 計測プロセス内で実行されており数値(6/10, 60.0%)はそのまま読める |
| src/source-snapshot.lisp | 親で実行 | 計測プロセス内で実行されており数値(119/130, 91.5%)はそのまま読める |
| src/spec-adapter-core.lisp | 親で実行 | 計測プロセス内で実行されており数値(648/777, 83.4%)はそのまま読める |
| src/spec-adapter-report.lisp | 親で実行 | 計測プロセス内で実行されており数値(3388/3803, 89.1%)はそのまま読める |
| src/spec-core-record.lisp | 親で実行 | 計測プロセス内で実行されており数値(725/800, 90.6%)はそのまま読める |
| src/state.lisp | 親で実行 | 6式中4式(defpackage/in-package/defclass/defvar)が定義系トップレベルフォームで計上対象外。残り2式(defun make-state とその本体)はテストで呼ばれカバー済みで実質100%。33.3%は未テストではない。詳細は「定義系トップレベルフォームの影響」参照 |
| src/system-loader-core.lisp | 親で実行 | 本番はワーカー内の load-system 実処理だが、system-loader-test.lisp が %redefinition-warning-p・%decide-suppress-redefinition 等を計測プロセス内から直接呼び出しており、数値(616/688, 89.5%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/system-loader.lisp | 親で実行 | 38式中定義系はdefpackage/in-packageの2式のみ。残り36式(define-toolマクロが展開するload-systemツール本体)のうち35式が未実行で、定義系トップレベルフォームの影響では説明できない正味のテスト不足。詳細は「定義系トップレベルフォームの影響」参照 |
| src/tcp.lisp | 親で実行 | 親プロセス内で動く |
| src/test-runner-core.lisp | 親で実行 | 本番はワーカー内の run-tests 実処理だが、test-runner-test.lisp が %ensure-system-loaded・%rove-purge-ghost-suites 等を計測プロセス内から直接呼び出しており、数値(2684/3339, 80.4%)は正しく出る。sb-cover のソース位置警告対象ファイルでもある(集計値は妥当)。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/test-runner.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/all.lisp | 親で実行 | 2式全て(defpackage/in-package)が定義系トップレベルフォーム。ファイル自身のコメントが「意図的にコードを持たない」ロード専用モジュールと明記しており、0/2は未テストではなく計上対象がそもそも無いことを示す。詳細は「定義系トップレベルフォームの影響」参照 |
| src/tools/clos-response-builders.lisp | 親で実行 | 計測プロセス内で実行されており数値(1074/1142, 94.0%)はそのまま読める |
| src/tools/define-tool.lisp | 親で実行 | 親プロセス内で動く。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/tools/helpers.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/pool-kill-worker.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/pool-status.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/registry.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/response-builders.lisp | 親で実行 | 親プロセス内で動く |
| src/tools/spec-entry.lisp | 親で実行 | 計測プロセス内で実行されており数値(287/315, 91.1%)はそのまま読める |
| src/tools/spec-response-builders.lisp | 親で実行 | 計測プロセス内で実行されており数値(3675/3912, 93.9%)はそのまま読める |
| src/tools/spec-tools.lisp | 親で実行 | 計測プロセス内で実行されており数値(72/92, 78.3%)はそのまま読める |
| src/utils/bounded-stream.lisp | 親で実行 | 計測プロセス内で実行されており数値(196/201, 97.5%)はそのまま読める |
| src/utils/clgrep.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/deadline.lisp | 親で実行 | 計測プロセス内で実行されており数値(200/214, 93.5%)はそのまま読める |
| src/utils/fasls.lisp | 親で実行 | 計測プロセス内で実行されており数値(147/149, 98.7%)はそのまま読める |
| src/utils/hash.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/lenient-read.lisp | 親で実行 | 親プロセス内で動く。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/utils/nesting.lisp | 親で実行 | 計測プロセス内で実行されており数値(308/315, 97.8%)はそのまま読める |
| src/utils/paths.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/printing.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/random.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/request-debugger-boundary-protocol.lisp | 親で実行 | declaim/defvar/defstruct/defgeneric の宣言が大半で関数本体は 1 つ。19/34(55.9%) の低さは主にこの比率による。詳細は「定義系トップレベルフォームの影響」参照 |
| src/utils/request-debugger-boundary.lisp | 親で実行 | 計測プロセス内で実行されており数値(179/192, 93.2%)はそのまま読める。sb-cover のソース位置警告対象ファイルの1つ(集計値は妥当、行単位のHTML着色のみ信頼性が低い) |
| src/utils/sanitize.lisp | 親で実行 | 親プロセス内で動く |
| src/utils/strings.lisp | 親で実行 | 親プロセス内で動く。scripts/coverage.ros --smoke の検算対象ファイル(既知の答え 18/21) |
| src/utils/system.lisp | 親で実行 | 親プロセス内で動く |
| src/validate.lisp | 親で実行 | 親プロセス内で動く |
| src/worker-client.lisp | 親で実行 | 親プロセス内で動く。ワーカー子プロセスを spawn・監視する側のコードであり、これ自体は親プロセスの責務 |
| src/worker/handlers.lisp | 親で実行 | 本番はワーカー子プロセス内で動くディスパッチ層だが、tests/worker-test.lisp の with-handler-server マクロが実プロセスを spawn せず bordeaux-threads のスレッドとして計測プロセス内で起動し実TCP接続で検証しているため、数値(361/451, 80.0%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/worker/init-hook.lisp | 親で実行 | 本番はワーカー内の非同期初期化ハンドラだが、tests/worker-init-hook-test.lisp:199-240 が bt:make-thread でサーバーを計測プロセス内のスレッドとして起動し、実TCPソケット越しに worker/init-start・worker/init-status という JSON-RPC メソッドを送って検証しており(handlers.lisp/server.lispと同じ機序で、関数を直接呼んでいるわけではない)、数値(236/265, 89.1%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/worker/main.lisp | ワーカー専用 | start・%try-start-swank・%install-signal-handlers・%start-parent-watchdogは実際にspawnされたワーカー子プロセス内でのみ実行される。tests/worker-test.lisp自身が「startを直接呼べない、start-accept-loop内でブロックするため」と明記しており、pool-startup-latency-test.lisp等が本物のSBCL子プロセスを起動して検証している。%output-handshake等の純粋関数のみ親プロセス内で直接テストされ、それが44/267(16.5%)の内訳。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/worker/server.lisp | 親で実行 | 本番はワーカー子プロセス内で動くTCPサーバーだが、with-handler-serverハーネス(bordeaux-threadsによるスレッド、実プロセスspawnなし)で計測プロセス内から直接駆動されており、数値(361/425, 84.9%)は正しく出る。詳細は「src/worker/ と *-core の判定根拠」参照 |
| src/yason-compat.lisp | 親で実行 | yason 0.7.x 用の互換シム。計測環境の yason 0.8.3 では defvar も defmethod も何もしないので 0/17 になる。振る舞いは tests/yason-compat-test.lisp が版によらず検証している。詳細は「定義系トップレベルフォームの影響」参照 |

## 計測実行時に除外したテスト

なし。

2026-10-07 の再計測では、quick tier の全スイートに `cl-mcp/tests::*process-tier-suites*`
の 15 スイートを加えた 88 スイート（`tests.lisp` の test-op が full tier で回すものと
同じ）が計測プロセス内で走り、rove の Summary は `All 88 tests passed.`、`✓` は
11,185 件、テストの `×` は 0 件だった。main ではテストが quick tier と process tier に
分かれ、`cl-mcp/tests` の `:depends-on` には quick tier しか入っていない。初回の
`test-package-names` はその `:depends-on` だけを見ていたので、そのままでは pool・
proxy・worker-client・tcp・http を動かす process tier が抜けていた。今回 process tier
も加えるように直してから計測している。

以下は 2026-08-01 の初回計測の記録である。

Task 4 のフル実行では計測プロセス内で `cl-mcp/tests` 全体（3552件の `✓`）が走り、
テスト失敗は0件だった（`project-scaffold-test` 内の意図的に赤くなる `rove-red`
フィクスチャ ―― `test-op` が失敗を正しく報告するかを確認するためにそれ自体が失敗する
ことをアサートしている ―― を除く。これはテストの失敗ではなく検証対象そのもの）。
`pool-startup-latency-test` の2つのタイミングアサーション（`initialize-pool` が
warmup=0/2 でそれぞれ 1.0秒/2.0秒以内に返ることを確認するテスト）もいずれも成功し
（実測 0.000秒）、しきい値を緩める変更は一切行っていない。計測を通すために除外・
無効化したテストは無い。

**未解明の差異**: 設計仕様のベースラインは 3,548 アサーションと記録している一方、
ここでの実測は 3,552 件の `✓` である。4件の差が同一コミット上の実測ドリフトなのか、
それとも「rove の `✓` 表示件数」と「アサーション数」という数え方の違いによるものなのか、
現時点では判別できていない。裏付けの再調査はせず、未解明のまま記録する。

## 0% 検出の検算記録

一度も呼ばれない関数を一時的に追加して確認した結果（設計仕様 §10 検算 2）:

- 追加した関数: `src/utils/strings.lisp` に `coverage-probe-never-called`（`if`/
  `evenp`/2つの`format`呼び出しを含み、一度も呼ばれない）
- 観測値: `expected (21 21 4 4)` に対して `actual (22 32 4 6)`
  （式ok +1: 21→22、式all +11: 21→32、分岐ok ±0: 4→4、分岐all +2: 4→6）
- HTML で目視確認した内訳: 式ok の +1 は新しい `defun` トップレベルフォーム自身
  （ロード時に関数を定義する副作用として実行済み扱いになる）に対応し、関数の**本体**
  （`if`/`evenp`/両方の`format`呼び出し）は `state-2`（Not executed）/`state-10`
  （Neither branch taken）としてすべて未実行のまま記録されていた。分岐カバレッジは
  `branch-ok` が不変のまま `branch-all` のみ+2で、`(evenp x)` の分岐は「どちらも
  通っていない」と正しく記録された。
- 結論: sb-cover は「フォームが存在するだけ」では ok にせず「実行されたか」を見て
  いる（ok と all が同率で増えていない。分岐カバレッジは想定通り不変）。

**重要な留保事項**: 上記の具体的な数値（`expected (21 21 4 4)` / `actual
(22 32 4 6)`）は、後に上書きされた `21/21` というベースラインの下で、かつ**ウォーム
キャッシュから**測定されたものである。現在のコールドキャッシュでの正しいベースラインは
`18/21`（`defpackage`/`in-package`/`declaim` の3式が定義系トップレベルフォームとして
最初から計上対象外という、上と同じ効果によるもの）である。**結論（sb-cover は存在では
なく実行を見ている）自体は揺るがないが、上記の絶対値はウォームキャッシュという条件に
依存した値であり、コールドキャッシュで再検算すれば数字自体は変わる**という点をセットで
記録しておく。
