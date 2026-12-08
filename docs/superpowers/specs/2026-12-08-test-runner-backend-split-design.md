# test-runner-core のバックエンド分割設計

> **改訂（2026-12-09）**: 外部レビューを受けて、次の 4 点を変えた。
> 1. モジュールを 13 から 10 にまとめた。`output` は `result` に、`deadline` は窓口に、`selection` は `protocol` に入れた。
> 2. 窓口が再 export する名前は、元のパッケージでも export する。
> 3. グローバル `asdf:perform` メソッドを worker 専用モジュールへ移す PR2 は中止した。2 つのメソッドを原因から不要にする設計を、別の設計書で起こす（後述「範囲外」）。
> 4. この PR は完成形ではなく、Phase 3 の中間の足場と位置づける。共通層に残るフレームワーク固有の処理は、下の「共通層に残るフレームワーク固有の処理」に挙げた。

## 目的

`src/test-runner-core.lisp`（3162 行）は、次の 8 つの役割を 1 ファイル 1 パッケージに抱えている。

- フレームワーク検出
- 結果と失敗詳細の組み立て
- 失敗値の安全な表示
- テスト名の解決
- 期限付き実行
- テストシステムの再ロードと「消えたテスト」の掃除
- Rove / FiveAM / Prove / ASDF それぞれの実行

この設計は RFC #486 Phase 3（#490）の最初の一歩として、**動作を変えずに分割する**ことだけを扱う。役割ごとにファイルとパッケージを分け、フレームワークごとの分岐を小さな CLOS プロトコルの後ろに置く。

### 範囲外

次の 4 点は、分割後の構造の上で別の設計として扱う。

- **グローバル `asdf:perform` メソッド 2 つの撤廃**。今は、ASDF がファイルを 1 つ読み込むたびに走る（親プロセス、SLIME/Sly と共有するイメージ、inline モードを含む）。原因は 2 つある。
  - `:around`（Rove のテストを登録したソースファイルの記録）が要る理由は 2 つある。
    - repl-eval が `with-compilation-unit (:override t :source-namestring "repl-eval")` でコンパイル単位をまるごと包み（`src/repl-core.lisp:162-167`）、中で呼ばれた `compile-file` の名前まで上書きする。
    - 関数やマクロの中で定義した deftest は、SBCL の名前が `(LAMBDA () :IN <関数名のシンボル>)` になり、ファイル名を持たない（2026-12-09 に確認）。そのため、普通にコンパイルしても `%function-file` が NIL を返す（`tests/test-runner-test.lisp` の `register-kept`）。
    - 2 つ目があるので、repl-eval の上書きを直すだけでは `:around` は不要にならない。当初この設計書に書いた「worker 専用にしても、run-tests を通せば実質的な機能後退はない」は、この 2 つ目を見落としていて誤りだった。
  - `:after`（Rove のファイル表のキーの付け替え）は、worker の FASL キャッシュ（#317）が `asdf:*user-cache*` の外にあり、Rove がソースパスへ戻せないために要る。
  - 目標は、共有イメージでテストランナーを読み込んでも ASDF にメソッドが増えないことである（`docs/v4-roadmap.md` の Phase 3：「inspect the ASDF methods in a shared image before and after loading the runner」）。そのうえで、worker と共有イメージの両方で、テストの選択が同じ精度で動くこと。
  - 有力なのは、load-system と run-tests が共有する再ロードの ASDF plan の中で、テストの由来の記録とキーの付け替えを行う案である。この場合、`:around` の 2 つ目の理由もそこで扱える。ただしそれだけでは、repl-eval の中から直接 `asdf:load-system` した場合を拾えないので、repl-eval の上書きの範囲を絞る修正と組み合わせる。再ロード処理の共通化は、この設計と一緒に行う。
- `load-system`（`system-loader-core`）と run-tests の再ロード処理の共通化（#490 の受け入れ条件の一部）。上のメソッド撤廃と一緒に設計する。
- 親プロセスがテストランナー一式（`test-runner/*` と `worker/fasl-cache`）を読み込む構造の見直し。worker pool では、親は中継と応答の整形だけで足りる。RFC #486 Phase 2（execution backend）で扱う。
- run-tests の open issue（#327–330、#408–412）
- ツールの出力・引数・名前の変更。誤ったエラー文言（後述）の修正もここに含む。

## 現状の依存関係

- 外から使われている export は 9 個ある。`run-tests`、`detect-test-framework`、`make-load-failure-result`、`make-timeout-result`、`coerce-timeout-seconds`、`call-with-test-run-deadline`、`*test-debug-output*`、`*load-lock-wrapper*`、`*max-test-output-length*` で、使い手は `src/proxy.lisp`、`src/test-runner.lisp`、`src/worker/handlers.lisp` である。
- テストは、シンボル 21 個（うち 19 個が内部）に `::` で触れている（`tests/test-runner-test.lisp` と `tests/project-scaffold-test.lisp`）。ほかの 3 つ（`tests/test-runner-deadline-test.lisp`、`tests/debugger-boundary-worker-test.lisp`、`tests/test-runner-test-debug-output.lisp`）は、export された名前だけを import している。
- `proxy` と `worker/handlers` は、汎用の `coerce-timeout-seconds` をテスト実行部品から import している。RFC が指摘した依存の逆転である。
- cl-mcp の外では、cl-harness がコメントで名前を出しているだけで、コードからの参照はない。
- `%ensure-system-loaded`（再ロード）は FiveAM の掃除と Rove の掃除を直接呼ぶ。一方で FiveAM の掃除は再ロード側の `%reloaded-files` を使う。そのため、素直にファイルを分けると循環依存になる。

## 設計

### モジュール構成

`src/test-runner/` に置く。package-inferred の慣例どおり、1 ファイルが 1 パッケージ（`cl-mcp/src/test-runner/<名前>`）である。行番号は分割前の `test-runner-core.lisp` のもの。

| ファイル | 中身 | 元の行 |
|---|---|---|
| `printing.lisp` | 失敗値の表示（`%printed`、`%nesting`、`%capped-text-stream`、スタックの余裕、`%source-text`） | 256–604 |
| `result.lisp` | 出力の捕捉（`*test-debug-output*`、`*max-test-output-length*`、`%make-capture-stream`）、`make-test-result`、`make-failure-detail`、`%test-name-package`、各 condition、`make-load-failure-result`、`make-resolution-failure-result`、`make-timeout-result`、`%format-load-error`、`%tail-lines`、`%erring-file-text` | 52–95、235–255、605–693、968–1199 |
| `detection.lisp` | `*test-framework-systems*`、依存名の走査、`%declared-test-frameworks`、`%framework-from-image` | 96–207 |
| `protocol.lisp` | 新規の generic function と既定メソッド、backend 一覧に加え、テスト名の解決（`%resolve-registered-test`、`%coerce-test-symbol`、`%selected-test-symbols`、`%qualified-test-name`）。`%registered-test-names`（877–886）は残す。本体は `(ecase framework ((:rove :fiveam) (backend-registered-tests framework)))` に縮め、2 つの分岐の本文は、それぞれ `rove` と `fiveam` のメソッドへ移す | 877–951、2836–2841 |
| `reload.lisp` | `*load-lock-wrapper*`、`%call-with-load-lock`、ASDF の計画とファイル・パッケージの把握、plan クラス、`%load-test-system`、`%ensure-system-loaded`、`%find-rove-test-sub-systems` | 62–76、1291–1402、1485–1660、1866–1878、2670–2785 のうち汎用のもの |
| `rove-report.lisp` | Rove の失敗詳細と集計 | 694–861、1661–1762 |
| `rove.lisp` | Rove の登録表、消えたテストの掃除、出力の捕捉、実行、選択、`%rove-key-files-by-source`、`*rove-test-source-files*`、2 つのグローバル `asdf:perform` メソッド（撤廃は範囲外） | 862–876、1403–1484、1763–2108、3061–3076 |
| `fiveam.lisp` | FiveAM のすべて | 2323–3060 のうち FiveAM 固有のもの |
| `prove.lisp` | Prove のすべて | 2178–2322 |
| `asdf-fallback.lisp` | `run-asdf-fallback` | 2109–2177 |

残りの置き場所は次のとおり。

- `src/test-runner-core.lisp` は互換の窓口として残す。持つのは次のもの。
  - `run-tests` の入口（3077–3162）
  - `detect-test-framework`（208–234）、`%resolve-framework`（952–967）
  - `call-with-test-run-deadline`（1258–1290）。`call-with-deadline-thread` の薄い包みで、使い手は窓口経由の `worker/handlers` だけ。

  上の 9 シンボルは、今と同じ名前で export する。`detect-test-framework` は FiveAM のスイート検索（`%find-fiveam-suites-for-system`）を呼ぶので、全 backend を import する窓口に置くと、新しい generic を足さずに本文を変えないで済む。
- 窓口が再 export する名前は、元のパッケージ（`result`、`reload`）でも export する。
- `coerce-timeout-seconds` と `%parse-plain-decimal`（1200–1257）は `src/utils/deadline.lisp` へ移す。`proxy` と `worker/handlers` は `utils/deadline` から直接 import する。窓口からの再 export は残す。

### 依存の向き

矢印は「import する」を表す。

```
test-runner-core (窓口) → 全 backend, asdf-fallback, reload, detection, result, protocol, utils/deadline
backend (rove / fiveam / prove)
                        → protocol, reload, detection, result, printing
prove                   → asdf-fallback   ※ prove は失敗時に ASDF で実行し直す
rove                    → rove-report
rove-report             → printing, result
asdf-fallback           → protocol, result
reload                  → protocol, detection, result
protocol                → result
result                  → printing
```

満たすべき条件は次の 2 つ。

- backend 同士は互いに import しない。
- `protocol`、`reload`、`detection`、`result`、`printing`、`asdf-fallback` は、どの backend も import しない。`asdf-fallback` は全 backend の最後の手段なので、backend から import してよい共通部品として扱う。

### 共通層に残るフレームワーク固有の処理

上の条件は import の向きについてのもので、共通層がどのフレームワークも知らないという意味ではない。動作を変えないために、次の処理を共通層に残している。次の段では、これらをプロトコルの側へ移す。

- `reload.lisp`：Rove の初期化のために標準の入出力構文で `"rove/main"` を読む plan（`%test-system-load-plan`、`%rove-main-load-action-p`）と、`%find-rove-test-sub-systems`（中身は依存名の接頭辞を見るだけ）
- `protocol.lisp`：`%resolve-registered-test` の `(eq framework :fiveam)` による FiveAM パッケージの探索
- 窓口：`detect-test-framework` の FiveAM スイート検索と、`run-tests` が持つライブラリの有無の判定（`(case fw (:rove "Rove") (:fiveam "FiveAM"))` と `find-package`）
- 掃除のフック 2 つ（`backend-forget-before-clear` と `backend-forget-after-asd-reload`）は、今の FiveAM と Rove の呼び出し位置をそのまま generic にしたもので、対称ではない。また、実行するフレームワークに関係なく全 backend について呼ばれる。次の段で、再ロードの共通化と合わせて形を見直す。
- `protocol.lisp`：`%registered-test-names` の `ecase` が今も `:rove` と `:fiveam` を名指ししているので、新しい backend の `backend-registered-tests` のメソッドは、これを外すまで受け付けられない（次の段）
- エラー文言 "Selective test execution is currently supported only with Rove" は、FiveAM もテストを選べるので事実と違う。動作を変えないこの PR では文言を保ち、新しいテストもこの文言を確かめる。文言を直す段で、テストも一緒に直す。

### プロトコル

フレームワークはキーワード（`:rove`、`:fiveam`、`:prove`、`:asdf`）で表し、メソッドは `(eql :rove)` などで特化する。新しいクラスは作らない。

| generic function | 役割 | 既定メソッド |
|---|---|---|
| `backend-run-system fw system-name` | システム全体を実行する | なし（各 backend が定義。T に対しては `asdf-fallback` が定義） |
| `backend-run-selected fw system-name test tests` | 選んだテストだけ実行する | 今の文言で error（Prove と ASDF はこれを使う） |
| `backend-registered-tests fw` | 選択の解決に使う登録済みテスト名の表 | NIL |
| `backend-forget-before-clear fw system-names` | `asdf:clear-system` の前の掃除（今の FiveAM の掃除） | 何もしない |
| `backend-forget-after-asd-reload fw system-name` | `.asd` を再読み込みした後の掃除（今の Rove の掃除） | 何もしない |

`protocol.lisp` は `*test-backends*`（`'(:rove :fiveam :prove :asdf)`）を持つ。`reload` はこの順に全 backend の掃除を呼び、各呼び出しを今と同じく `ignore-errors` で包む。今のコードもフレームワークに関係なく両方の掃除を呼んでいるので、呼ばれる掃除の内容、順序、失敗の握りつぶし方は変わらない。

窓口の `run-tests` は、今の `case fw` を generic の呼び出しに置き換える。ただし次の判断は窓口に残し、分岐の条件と文言は今のままにする。

- フレームワークのライブラリが読み込まれていなければ ASDF で代わりに実行する。
- 選択実行を頼まれたのに対応するライブラリがなければ error にする。

### 変更の進め方

1. 定義の移動は、行範囲を切り出すスクリプト（`split2.py`）で行い、本文を変えないことを機械的に保証する。プロジェクトの「Lisp をシェルで操作しない」規則の例外として、ユーザーが承認した。
2. `protocol.lisp` を足し、次の 3 つを generic の呼び出しに置き換える。本体が変わる定義はこの 3 つだけにする。
   - `%ensure-system-loaded` の掃除の呼び出し
   - `run-tests` の分岐
   - `%registered-test-names`（残す。本体を generic の `backend-registered-tests` を呼ぶ `ecase` に縮める）
3. `coerce-timeout-seconds` と `%parse-plain-decimal` を `src/utils/deadline.lisp` へ移し、`proxy` と `worker/handlers` の import を直す。
4. 窓口の `test-runner-core` を、入口と再 export だけにする。
5. テストの `cl-mcp/src/test-runner-core::<内部シンボル>` を、新しい置き場所のパッケージに書き換える。テストの中身は変えない。
6. `tests/phase1-layers-test.lisp` に依存の向きの検査を、`tests/test-runner-protocol-test.lisp` にプロトコルと窓口の検査を足す。

### 動作が変わっていないことの確かめ方

**定義の棚卸し**
分割前の `test-runner-core.lisp` と、分割後の `src/test-runner/*.lisp`、`src/utils/deadline.lisp`、窓口から、トップレベル定義を取り出して比べる。各定義が分割後にちょうど 1 回だけ現れ、本文が一致することを確かめる。例外は次の 3 つで、一覧として PR に書く。

- 本体を変えた `%ensure-system-loaded` と `run-tests`、本体を縮めた `%registered-test-names`（その 2 つの分岐は `backend-registered-tests` のメソッド本文と比べる）
- 新しく足したプロトコルの定義とメソッド
- パッケージ定義

比較はスクリプト（`inventory.py`）で行い、結果を PR に貼る。

**依存の向き**
`tests/phase1-layers-test.lisp` で、ASDF の依存グラフについて次を検査する。

- 窓口がすべてのモジュールを読み込む。
- 各 backend の依存に、ほかの backend がない。
- 共通層の依存に、どの backend もない。

**窓口の互換**
`cl-mcp/src/test-runner-core` の export の集合が 9 シンボルのままであることを、テストで確かめる。

**コンパイルとテスト**
検証はすべて、`git archive` したコピーを、CI と同じ `CL_SOURCE_REGISTRY` 方式で新しい SBCL に読ませて行う。作業ツリーにある無関係な変更と、MCP の worker の状態に影響されないためである。

- `cl-mcp` と `cl-mcp/src/worker/main` を新しいパスで全コンパイルし、警告が分割前と同じであることを確かめる。
- `mallet` で lint する（CLAUDE.md と同じ glob）。
- **`test-runner-test` は deftest を 1 本ずつ `rove:run-test` で回し、分割の前後で結果が一致することを確かめる。**
  - 手元の環境では、このスイートを 1 回の `rove:run` でまとめて回すと、2 本目の run-tests テストの開始時に Rove のレポーターの中で止まる（`-4 is not of type (UNSIGNED-BYTE 44)`）。`:style :none` や `:dot` でも同じだった。分割前の main でも同じで、CI では緑である。
  - 1 本ずつなら 104 本すべてを回せる。分割前（`79c010f`）は 98 本が通り、3 本が失敗、3 本が同じレポーターのエラーになる。
- 残りの quick tier（`test-runner-test` を除く全スイート）と full tier を、分割の前後で比べる。
- `test-runner-test` を含めた本来の full tier は、PR の CI（`CL_MCP_TEST_TIER=full rove cl-mcp.asd`）で確かめる。

cl-mcp の契約 bundle が扱う関数（`ensure-trailing-newline` など、CLAUDE.md に列挙されたもの）には触れないので、`spec-check` は不要である。

## リスクと対策

| リスク | 対策 |
|---|---|
| 移すときに本文が変わる | 定義の棚卸しスクリプトで本文の一致を確かめる |
| 循環依存がコンパイル時まで見えない | 依存の向きを `phase1-layers-test` で検査する。package-inferred の循環は ASDF がロード時に報告する |
| 掃除の順序が変わり、消えたテストが残る | `*test-backends*` の順と `ignore-errors` の包み方を今のコードに合わせ、`test-runner-test` の ghost suite 系のテストを 1 本ずつの比較で確かめる |
| worker のイメージが古いままテストが落ちる | 検証は新しいプロセスで行う。MCP の worker で `run-tests` を回して判断しない |
| 外部の利用者が内部シンボルを使っている | 調べた範囲（cl-harness）にはコードからの参照がない。窓口の export は維持する |
| `test-runner-test` が手元で全体としては回らない | 1 本ずつの比較で中身を確かめ、全体は CI で確かめる |
