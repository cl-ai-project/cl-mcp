# test-runner-core のバックエンド分割 実装計画

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

> **改訂（2026-12-09）**: 外部レビューを受けて計画を変えた（設計書の冒頭の改訂を参照）。
> - Task 0〜2 は完了している（`0f6b239`）。
> - Task 3 の CLAUDE.md の更新は `d6ff6df` としてコミット済み。Task 3 の tier の実行は、`origin/main` の基準値を取るところまでで打ち切った。
> - **Task 4〜6（PR2：worker 専用モジュールへの移動）は中止した。** 2 つのグローバルメソッドを原因から無くす設計は、別の設計書で扱う。
> - 代わりに **Task 7（モジュールを 10 にまとめ直す）** と **Task 8（PR1 の検証の改訂版）** を行う。
> - Task 7 と Task 8 は付録 F の `split2.py` と、付録 C の最新の `verify.sh`（`pertest` モードを含む）を使う。

**Goal:** `src/test-runner-core.lisp`（3162 行）を、動作を変えずに `src/test-runner/` のモジュールと小さな CLOS プロトコルに分ける（当初は 13 モジュール、改訂後は 10 モジュール）。当初はグローバルな `asdf:perform` メソッド 2 つを worker 専用モジュールへ移す PR2 も含めていたが、中止した。

**Architecture:** 各フォームは行範囲を切り出すスクリプトで本文を変えずに移し、変えるのは 3 つの定義だけ（`%ensure-system-loaded`、`run-tests`、`%registered-test-names`）。フレームワークごとの分岐は `(eql :rove)` などに特化した 5 つの generic function に置き換える。`test-runner-core` は同じ 9 シンボルを export する窓口として残す。検証は毎回 `git archive` したコピーを、CI と同じ `CL_SOURCE_REGISTRY` 方式で新しい SBCL に読ませて行う。

**Tech Stack:** SBCL 2.5.0 / ASDF package-inferred-system / Rove（上流 `ad016fa`）/ mallet / Python 3（移動と検査のスクリプト）

設計書: `docs/superpowers/specs/2026-12-08-test-runner-backend-split-design.md`

## Global Constraints

- 外から見える動作を変えない。ツールの出力、引数、エラー文言、ログの文言は一字一句同じ。
- `cl-mcp/src/test-runner-core` の export は次の 9 個のまま：`run-tests`、`detect-test-framework`、`make-load-failure-result`、`make-timeout-result`、`coerce-timeout-seconds`、`call-with-test-run-deadline`、`*test-debug-output*`、`*load-lock-wrapper*`、`*max-test-output-length*`。
- 移す定義の本文は変えない。例外は `%ensure-system-loaded`、`run-tests`、`%registered-test-names` の 3 つ（PR1）と、`%rove-key-files-by-source` の docstring 1 文（PR2）だけ。
- 依存の向き：backend（`rove`、`fiveam`、`prove`）同士は互いに import しない。`protocol`、`selection`、`reload`、`detection`、`result`、`asdf-fallback` はどの backend も import しない。PR2 以降、`cl-mcp`、`cl-mcp/server`、`cl-mcp/src/test-runner-core` は `cl-mcp/src/worker/test-runner-hooks` に依存しない。
- 作業は `main` ではなくブランチで行う。`git add` には必ずパスを明示する。作業ツリーにある、この作業と無関係な未コミットの変更は stage しない、stash しない、変更しない。
- テストの判定は `verify.sh`（付録 C）で、コミットまたはスナップショット（付録 D）を対象に行う。MCP の worker で `run-tests` を回して判断しない（worker 自身がテストランナーを使っているので、分割中のコードを読み込ませると判断が狂う）。
- Commit と push、PR の作成はユーザーの指示があってから行う。コミットメッセージの末尾は `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`。

## この計画の前提になっている事実（計画作成時に確認済み）

- `split.py` を HEAD `79c010f` のコピーで試走した結果は次のとおり。
  - `cl-mcp` と `cl-mcp/src/worker/main` を新しいパスで全コンパイルして、WARNING は 0 件。style-warning は分割前と同じ 7 件で、内容も一致した（`SUCCESSP`/`RESULTS` の ignore 宣言 3 件、`ARGS` 未使用 2 件、`ECHO-STREAM` clause 1 件、`WORKER-ID` 1 件）。
  - `undefined function` / `undefined variable` は 0 件。
  - mallet は警告なし。
  - `inventory.py` は 137 フォーム中 134 フォームを原文どおりと判定し、変更は上の 3 つだけ。
- **手元の環境では、分割前の main でも `test-runner-test` が Rove のレポーター内で落ちる**（`The value -4 is not of type (UNSIGNED-BYTE 44)`、`ROVE/MISC/STREAM::INDENT-STREAM`）。
  - 本来の作業ツリーで `rove tests/test-runner-test.lisp` を実行しても、上流の Rove（`ad016fa`）を使っても、同じく落ちる。
  - 一方、CI は `79c010f` で緑である。
  - 手元の quick tier と full tier も、このスイートで全体が中断する（分割前の `79c010f` で確認）。
  - そのため手元では、`test-runner-test` を除いた全スイートを `verify.sh ... quick-except|full-except test-runner-test` で回し、`test-runner-test` 単独は「分割の前後で同じ場所、同じ止まり方」で判定する。`test-runner-test` の中身の判定は PR の CI に任せる。
- 手元の `~/.roswell/local-projects/fukamachi/rove` は `cacea73`（2024-06-20）で、上流の HEAD（`ad016fa`）より古い。検証では `/tmp/trsplit/rove-upstream` に clone した上流版を使い、ユーザーの local-projects には触れない。
- 親プロセス（MCP サーバ）は、再起動するまで新しいパッケージを知らない。新しいパッケージ名で修飾したシンボルを含むファイルは、`lisp-edit-form` / `lisp-patch-form` で読めないことがある。この計画では、そうしたファイルの編集はスクリプトか fs-write-file で行い、1 か所の docstring 修正だけ text Edit＋mallet にしている（memory の `parent-image-stale-after-new-export` と同じ扱い）。

## ファイル構成

> この節は当初の 13 モジュール案と PR2 のもの。最終的な構成は Task 7 と設計書の「モジュール構成」を参照。

PR1 で作るファイル（`src/test-runner/`、各ファイルが 1 パッケージ `cl-mcp/src/test-runner/<名前>`）:

| ファイル | 責務 |
|---|---|
| `output.lisp` | 出力の捕捉（`*test-debug-output*`、`*max-test-output-length*`、`%make-capture-stream`） |
| `printing.lisp` | 失敗値を、文字数・深さ・スタックの上限内で表示する |
| `result.lisp` | 結果表と失敗詳細、各 condition、実行できなかった run の結果 |
| `detection.lisp` | システムが宣言しているフレームワークの判定（直接・推移的） |
| `deadline.lisp` | `call-with-test-run-deadline` |
| `protocol.lisp` | 5 つの generic function と `*test-backends*` |
| `selection.lisp` | `test` / `tests` の名前解決 |
| `reload.lisp` | テストシステムの強制再ロードと、再ロードが触れるファイル・パッケージの把握 |
| `asdf-fallback.lisp` | `asdf:test-system` による実行と、T に対する `backend-run-system` |
| `rove-report.lisp` | Rove の結果からの失敗詳細と集計 |
| `rove.lisp` | Rove backend |
| `prove.lisp` | prove backend |
| `fiveam.lisp` | FiveAM backend |

PR1 で変えるファイル:
- `src/test-runner-core.lisp`：窓口だけにする（`detect-test-framework`、`%resolve-framework`、`run-tests`）
- `src/utils/deadline.lisp`：`%parse-plain-decimal` と `coerce-timeout-seconds` を受け入れる
- `src/proxy.lisp`、`src/worker/handlers.lisp`：`coerce-timeout-seconds` を `utils/deadline` から import する
- `tests/test-runner-test.lisp`、`tests/project-scaffold-test.lisp`：`cl-mcp/src/test-runner-core::<内部>` を新しい置き場所に書き換える
- 新規 `tests/test-runner-protocol-test.lisp`、`tests/phase1-layers-test.lisp`（deftest 追加）、`tests.lisp`（登録）、`CLAUDE.md`（Architecture 表）

PR2 で作るファイル・変えるファイル:
- 新規 `src/worker/test-runner-hooks.lisp`：2 つの `asdf:perform` メソッド
- `src/test-runner/rove.lisp`：メソッドを除き、`%registered-rove-tests`、`%rove-key-files-by-source`、`*rove-test-source-files*` を export する
- `src/worker/main.lisp`：フックを import する
- `tests/test-runner-test.lisp`：フックを import する
- `tests/phase1-layers-test.lisp`（deftest 追加）、`docs/tools.md`（inline の制限 1 文）

---

### Task 0: 準備（ブランチ、スクリプト、基準値）

**Files:**
- Create: `/tmp/trsplit/split.py`、`/tmp/trsplit/inventory.py`、`/tmp/trsplit/verify.sh`、`/tmp/trsplit/snapshot.sh`、`/tmp/trsplit/hooks.py`（いずれもリポジトリの外、コミットしない）

**Interfaces:**
- Produces: `verify.sh REF compile|quick|full|suite NAME...`（REF は git ref かディレクトリ）、`snapshot.sh PATH...`（commit id を出力）、基準値ファイル `/tmp/trsplit/baseline.txt`

- [ ] **Step 1: スクリプトを置く**

`/tmp/trsplit/` に付録 A〜E のスクリプトがなければ、付録の内容をそのまま書き出す。上流の Rove を clone する。

```bash
mkdir -p /tmp/trsplit && cd /tmp/trsplit
ls split.py inventory.py verify.sh snapshot.sh hooks.py   # なければ付録から作る
chmod +x verify.sh snapshot.sh
[ -d rove-upstream ] || git clone -q https://github.com/fukamachi/rove rove-upstream
git -C rove-upstream log -1 --format='%h %ad' --date=short
```

Expected: 5 ファイルがあり、Rove は `ad016fa 2026-10-07` 以降。

- [ ] **Step 2: ブランチを切る**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git fetch origin main
git switch -c refactor/test-runner-split origin/main
git status --short
```

Expected: ブランチが切り替わる。`git status` には上の Global Constraints に挙げた無関係な変更だけが出る（そのまま残す）。

- [ ] **Step 3: origin/main が計画の前提どおりか確かめる**

```bash
git log -1 --format=%h origin/main
wc -l src/test-runner-core.lisp
python3 -I -c "
import re
starts=[i+1 for i,l in enumerate(open('src/test-runner-core.lisp').read().split('\n')) if l.startswith('(')]
src=open('/tmp/trsplit/split.py').read()
table=eval(re.search(r'FORM_STARTS = (\[.*?\])', src, re.S).group(1))
print('form starts match' if starts==table else 'FORM STARTS DIFFER: '+str(sorted(set(starts)^set(table))))
"
```

Expected: `3162 src/test-runner-core.lisp` と `form starts match`。

違っていたら（origin/main で `test-runner-core.lisp` が変わっていたら）先へ進まず、次の手順で直す。
1. `lisp-read-file`（`collapsed: true`）で新しいフォームの開始行を取り、`split.py` の `FORM_STARTS` と `MODULES` を更新する。
2. 新しく増えた定義は、設計書の「どのフレームワークの内部にも触れないものは共通側、触れるものはその backend」という規則で置き場所を決める。
3. Step 4 以降の基準を取り直す。

- [ ] **Step 4: 分割前の基準値を取る**

```bash
cd /tmp/trsplit
./verify.sh origin/main compile         | tee baseline.txt
./verify.sh origin/main suite test-runner-test | tee -a baseline.txt
./verify.sh origin/main suite test-runner-deadline-test project-scaffold-test | tee -a baseline.txt
```

Expected:
- 1 本目は `VERIFY-OK ..., 7 warnings` で、7 件はすべて `COPY-STYLE-WARNING`。
- 2 本目は、手元の環境では `VERIFY-FAILED: The value` で終わる可能性が高い（前提の節を参照）。結果をそのまま記録し、そのログについて `grep -c '✓'` の件数と、最後に始まった deftest 名を `baseline.txt` に書き足す。
- 3 本目は `FAILED=NIL` のはず。そうでなければ結果を記録する。

- [ ] **Step 5: quick tier の基準値を取る（裏で実行、数分）**

手元では `test-runner-test` で quick tier 全体が止まる（前提の節）。そのため、それを除いた残りの全スイートを、test-op と同じく 1 回の `rove:run` で回す。

```bash
./verify.sh origin/main quick-except test-runner-test > baseline-quick.txt 2>&1; tail -4 baseline-quick.txt
```

Expected: `SUITES=81 skipped=("cl-mcp/tests/test-runner-test")` と `FAILED=NIL`（計画作成時に `79c010f` で確認した値は付録の後ろの「計画作成時の基準値」に書いてある）。緑でなければ、失敗したテストを記録する。分割後はこれと**同じ結果**であることを求める。

---

### Task 1: 新しい構造を検査するテストを先に書く（RED）

**Files:**
- Create: `tests/test-runner-protocol-test.lisp`
- Modify: `tests.lisp`（`:import-from` の一覧、`cl-mcp/tests/test-runner-test` の直後）
- Modify: `tests/phase1-layers-test.lisp`（最後の deftest の後ろに追加）

**Interfaces:**
- Consumes: Task 2 で生まれるパッケージ `cl-mcp/src/test-runner/protocol` の export（`*test-backends*`、`backend-run-system`、`backend-run-selected`、`backend-registered-tests`、`backend-forget-before-clear`、`backend-forget-after-asd-reload`）と、ASDF システム名 `cl-mcp/src/test-runner/<名前>`
- Produces: スイート `cl-mcp/tests/test-runner-protocol-test`、deftest `test-runner-layer-dependencies`

- [ ] **Step 1: プロトコルのテストを書く**

新しいファイルなので `fs-write-file` で作る（パッケージが親にまだないので、`lisp-edit-form` は使わない）。

```lisp
;;;; tests/test-runner-protocol-test.lisp
;;;;
;;;; The test runner's backend protocol, and the names its facade keeps.

(defpackage #:cl-mcp/tests/test-runner-protocol-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:testing)
  ;; The facade, which loads every backend.
  (:import-from #:cl-mcp/src/test-runner-core)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:*test-backends*
                #:backend-run-system
                #:backend-run-selected
                #:backend-registered-tests
                #:backend-forget-before-clear
                #:backend-forget-after-asd-reload))

(in-package #:cl-mcp/tests/test-runner-protocol-test)

(defun %eql-method (generic framework arity)
  "Return GENERIC's primary method specialized on (EQL FRAMEWORK), or NIL."
  (find-method generic '()
               (cons (sb-mop:intern-eql-specializer framework)
                     (make-list (1- arity) :initial-element (find-class t)))
               nil))

(deftest backends-are-listed-in-reload-order
  (ok (equal '(:rove :fiveam :prove :asdf) *test-backends*)
      "the reload calls the backends' hooks in this order"))

(deftest every-framework-backend-runs-a-system
  (dolist (framework '(:rove :fiveam :prove))
    (testing (string framework)
      (ok (%eql-method #'backend-run-system framework 2)
          "the facade loaded this backend's method")))
  (ok (find-method #'backend-run-system '() (list (find-class t) (find-class t)) nil)
      ":asdf and unknown frameworks fall back to asdf:test-system"))

(deftest only-rove-and-fiveam-select-tests
  (dolist (framework '(:prove :asdf :unknown))
    (testing (string framework)
      (ok (handler-case
              (progn (backend-run-selected framework "no-such-system" "x::y" nil) nil)
            (simple-error (e)
              (equal "Selective test execution is currently supported only with Rove"
                     (princ-to-string e))))
          "selection is refused with the message run-tests always gave")))
  (dolist (framework '(:rove :fiveam))
    (testing (string framework)
      (ok (%eql-method #'backend-run-selected framework 4)
          "this backend selects tests"))))

(deftest hooks-default-to-doing-nothing
  (ok (null (backend-registered-tests :prove)) "no registry without a method")
  (ok (null (backend-forget-before-clear :rove '("x"))) "no-op before clearing")
  (ok (null (backend-forget-after-asd-reload :fiveam "x")) "no-op after the .asd reload"))

(deftest reload-hooks-belong-to-their-backends
  (ok (%eql-method #'backend-forget-before-clear :fiveam 2)
      "FiveAM forgets its tests before the systems are cleared")
  (ok (%eql-method #'backend-forget-after-asd-reload :rove 2)
      "Rove forgets its suites after the .asd is read again"))

(deftest facade-keeps-its-exports
  (let ((names '()))
    (do-external-symbols (symbol '#:cl-mcp/src/test-runner-core)
      (push (symbol-name symbol) names))
    (ok (equal (sort names #'string<)
               (sort (list "RUN-TESTS" "DETECT-TEST-FRAMEWORK" "MAKE-LOAD-FAILURE-RESULT"
                           "MAKE-TIMEOUT-RESULT" "COERCE-TIMEOUT-SECONDS"
                           "CALL-WITH-TEST-RUN-DEADLINE" "*TEST-DEBUG-OUTPUT*"
                           "*LOAD-LOCK-WRAPPER*" "*MAX-TEST-OUTPUT-LENGTH*")
                     #'string<))
        "the nine names other modules import are still exported")))

(deftest coerce-timeout-seconds-has-one-home
  (ok (eq (find-symbol "COERCE-TIMEOUT-SECONDS" '#:cl-mcp/src/test-runner-core)
          (find-symbol "COERCE-TIMEOUT-SECONDS" '#:cl-mcp/src/utils/deadline))
      "the facade re-exports the symbol utils/deadline defines"))
```

- [ ] **Step 2: tests.lisp に登録する**

`lisp-patch-form` で `tests.lisp` の `defpackage cl-mcp/tests` を直す。`form_type` は `defpackage`、`form_name` は `cl-mcp/tests`。

- `old_text`: `  (:import-from #:cl-mcp/tests/test-runner-test)`
- `new_text`: `  (:import-from #:cl-mcp/tests/test-runner-test)\n  (:import-from #:cl-mcp/tests/test-runner-protocol-test)`

- [ ] **Step 3: 層のテストを足す**

`lisp-edit-form` で `tests/phase1-layers-test.lisp` に追加する。`form_type` は `deftest`、`form_name` は `public-symbols-survive-reloading`、`operation` は `insert_after`。

```lisp
(deftest test-runner-layer-dependencies
  (let ((backends '("cl-mcp/src/test-runner/rove" "cl-mcp/src/test-runner/fiveam"
                    "cl-mcp/src/test-runner/prove"))
        (shared '("cl-mcp/src/test-runner/protocol" "cl-mcp/src/test-runner/selection"
                  "cl-mcp/src/test-runner/reload" "cl-mcp/src/test-runner/detection"
                  "cl-mcp/src/test-runner/result" "cl-mcp/src/test-runner/asdf-fallback"))
        (facade (%system-dependencies "cl-mcp/src/test-runner-core")))
    (dolist (backend backends)
      (testing backend
        (ok (member backend facade :test #'equal) "the facade loads it")
        (ok (null (intersection (remove backend backends :test #'equal)
                                (%system-dependencies backend) :test #'equal))
            "a backend never loads another backend")))
    (dolist (part shared)
      (testing part
        (ok (member part facade :test #'equal) "the facade loads it")
        (ok (null (intersection backends (%system-dependencies part) :test #'equal))
            "a shared part never loads a backend")))))
```

- [ ] **Step 4: RED を確かめる**

```bash
cd /tmp/trsplit
c=$(./snapshot.sh tests/test-runner-protocol-test.lisp tests.lisp tests/phase1-layers-test.lisp)
./verify.sh $c suite test-runner-protocol-test
./verify.sh $c suite phase1-layers-test
```

Expected:
- 1 本目は `VERIFY-FAILED: ... CL-MCP/SRC/TEST-RUNNER/PROTOCOL ... does not exist`（パッケージがまだない）。
- 2 本目は `FAILED=("cl-mcp/tests/phase1-layers-test")`。`the facade loads it` が × になる。

コミットはしない（Task 2 で実装と一緒にコミットする）。

---

### Task 2: 分割を実行する（GREEN）（13 モジュール版。Task 7 で 10 モジュールに作り直した）

**Files:**
- Create: `src/test-runner/*.lisp`（13 ファイル）
- Modify: `src/test-runner-core.lisp`、`src/utils/deadline.lisp`、`src/proxy.lisp`、`src/worker/handlers.lisp`、`tests/test-runner-test.lisp`、`tests/project-scaffold-test.lisp`

**Interfaces:**
- Consumes: Task 1 のテスト
- Produces: パッケージ `cl-mcp/src/test-runner/protocol`。export は `*test-backends*`、`backend-run-system (framework system-name)`、`backend-run-selected (framework system-name test tests)`、`backend-registered-tests (framework)`、`backend-forget-before-clear (framework system-names)`、`backend-forget-after-asd-reload (framework system-name)`。
- Produces: パッケージ `cl-mcp/src/test-runner/rove`。PR2 の `hooks.py` は、ここにある `%registered-rove-tests`、`%rove-key-files-by-source`、`*rove-test-source-files*` と、2 つの `(defmethod asdf:perform :after|:around ((operation asdf:load-op) (component asdf:cl-source-file))` を前提にする。

- [ ] **Step 1: 分割スクリプトを実行する**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
python3 -I /tmp/trsplit/split.py .
```

Expected: `rewrote tests/test-runner-test.lisp`、`rewrote tests/project-scaffold-test.lisp` に続いて、モジュールごとの行数と import 先の一覧が出る（`core` は約 102 行、`rove` は約 452 行、`fiveam` は約 664 行）。`split.py: ...` で止まったら何も書かれていないことを `git status` で確かめ、メッセージの指す前提（Task 0 Step 3）を見直す。

- [ ] **Step 2: 本文が変わっていないことを確かめる**

```bash
git show origin/main:src/test-runner-core.lisp > /tmp/trsplit/before.lisp
git show origin/main:src/utils/deadline.lisp > /tmp/trsplit/deadline-before.lisp
python3 -I /tmp/trsplit/inventory.py /tmp/trsplit/before.lisp \
  --baseline /tmp/trsplit/deadline-before.lisp -- \
  src/test-runner/*.lisp src/test-runner-core.lisp src/utils/deadline.lisp
git diff --stat origin/main -- src/proxy.lisp src/worker/handlers.lisp tests/project-scaffold-test.lisp tests/test-runner-test.lisp
```

Expected:
- `original forms: 137; moved verbatim: 134`
- `CHANGED %ensure-system-loaded, %registered-test-names, run-tests`
- `INVENTORY-OK`
- `proxy` と `handlers` は import 句の 1〜2 行だけが変わり、2 つのテストファイルは `test-runner-core::` を書き換えた行だけが変わる。

- [ ] **Step 3: 変えた 3 つの定義を目で確かめる**

```bash
git diff origin/main -- src/test-runner-core.lisp | grep -A22 '(let ((library'
grep -n -A3 'dolist (framework \*test-backends\*)' src/test-runner/reload.lisp
grep -n -A4 'defun %registered-test-names' src/test-runner/selection.lisp
```

Expected:
- `run-tests` の分岐は、付録 A の `RUN_TESTS_DISPATCH` と同じ。
- `reload.lisp` に `dolist (framework *test-backends*)` が 2 か所ある（`backend-forget-before-clear` と `backend-forget-after-asd-reload`）。
- `%registered-test-names` は `((:rove :fiveam) (backend-registered-tests framework))` だけになっている。

- [ ] **Step 4: lint**

```bash
mallet *.lisp ext/*.lisp ext/*/*.lisp src/*.lisp src/*/*.lisp \
  tests/*.lisp tests/{fixtures,tools,utils}/*.lisp \
  specs/*.lisp specs/{tools,utils}/*.lisp scripts/*.lisp
```

Expected: `✓ No problems found.`（`src/*/*.lisp` が `src/test-runner/*.lisp` を含む）

- [ ] **Step 5: GREEN を確かめる（コンパイルと対象スイート）**

```bash
cd /tmp/trsplit
c=$(./snapshot.sh src/test-runner src/test-runner-core.lisp src/utils/deadline.lisp \
      src/proxy.lisp src/worker/handlers.lisp tests/test-runner-test.lisp \
      tests/project-scaffold-test.lisp tests/test-runner-protocol-test.lisp tests.lisp \
      tests/phase1-layers-test.lisp)
echo $c > pr1-snapshot.txt
./verify.sh $c compile
./verify.sh $c suite test-runner-protocol-test phase1-layers-test
./verify.sh $c suite test-runner-test
./verify.sh $c suite test-runner-deadline-test project-scaffold-test
```

Expected:
- `compile` は `VERIFY-OK ..., 7 warnings` で、7 件の内容は `baseline.txt` の 7 件と同じ（`COPY-WARNING` は 0 件）。
- 2 本目は `FAILED=NIL`。
- 3 本目は `baseline.txt` の `test-runner-test` と同じ結果になる。✓ の件数、最初に失敗したテスト名、終わり方を比べる。基準が `VERIFY-FAILED: The value` なら、ここも同じ場所（`run-tests-contains-required-fields` の開始時）で同じ終わり方をすること。違いが出たら分割が原因なので、先へ進まず原因を調べる。
- 4 本目は `FAILED=NIL`（`baseline.txt` の同じ 2 スイートと同じ）。

- [ ] **Step 6: コミット**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git add src/test-runner src/test-runner-core.lisp src/utils/deadline.lisp \
  src/proxy.lisp src/worker/handlers.lisp tests/test-runner-test.lisp \
  tests/project-scaffold-test.lisp tests/test-runner-protocol-test.lisp tests.lisp \
  tests/phase1-layers-test.lisp
git status --short   # 無関係な変更が stage されていないことを確かめる
git commit -F - <<'EOF'
test-runner: split the backends behind a protocol

src/test-runner-core.lisp held eight responsibilities in 3162 lines.  Its
forms move unchanged to thirteen modules under src/test-runner/, one per
responsibility and one per framework.  Five generic functions, specialized
on the framework keyword, replace the dispatch in run-tests, the purges in
%ensure-system-loaded and the registry lookup in %registered-test-names, so
no backend loads another and the shared parts load none.

test-runner-core keeps the nine names other modules import.
coerce-timeout-seconds now lives in utils/deadline, where proxy and the
worker handlers import it from.

Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>
EOF
```

---

### Task 3: PR1 の仕上げと全体検証（Step 1 のみ実施。Step 2 以降は Task 8 に置き換え）

**Files:**
- Modify: `CLAUDE.md`（Architecture 表の Tests 行）

**Interfaces:**
- Consumes: Task 2 のコミット
- Produces: PR1 のブランチ `refactor/test-runner-split`（push と PR はユーザーの指示があってから）

- [ ] **Step 1: CLAUDE.md の表を直す**

Edit ツール（Markdown なので通常の Edit）で次の行を置き換える。

- 旧: ``| Tests | `src/test-runner.lisp`, `src/test-runner-core.lisp` | `run-tests`: Rove/FiveAM/prove detection, structured results |``
- 新: ``| Tests | `src/test-runner.lisp`, `src/test-runner-core.lisp`, `src/test-runner/` | `run-tests`: Rove/FiveAM/prove detection, structured results; one backend per framework behind `src/test-runner/protocol.lisp` |``

```bash
git add CLAUDE.md
git commit -m "docs: list the test-runner modules in CLAUDE.md

Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>"
```

- [ ] **Step 2: quick tier（`test-runner-test` を除く全スイート）**

```bash
cd /tmp/trsplit && ./verify.sh refactor/test-runner-split quick-except test-runner-test > pr1-quick.txt 2>&1; tail -4 pr1-quick.txt
```

Expected: `baseline-quick.txt` と同じ（`SUITES=82` と `FAILED=NIL`。Task 1 で `test-runner-protocol-test` を 1 本足したので、基準より 1 多い）。差があれば、そのスイートを `verify.sh ... suite <名前>` で分割の前後について回して比べる。

- [ ] **Step 3: full tier（worker と timeout に触れているため。15 分前後）**

```bash
cd /tmp/trsplit
./verify.sh origin/main full-except test-runner-test > baseline-full.txt 2>&1; tail -4 baseline-full.txt
./verify.sh refactor/test-runner-split full-except test-runner-test > pr1-full.txt 2>&1; tail -4 pr1-full.txt
```

Expected: 2 本の結果が一致する（どちらも `FAILED=NIL` が望ましい）。process tier のスイートは実際に worker を起動する。worker は環境変数 `CL_SOURCE_REGISTRY` を受け継ぐので、コピーのコードで動く。一致しなければ、失敗したスイートを `suite` で分割の前後について回して比べる。

`test-runner-test` を含めた本来の full tier は、PR の CI（`CL_MCP_TEST_TIER=full rove cl-mcp.asd`）で確かめる。PR を作った後、CI の Test ジョブが緑であることを完了の条件にする。

- [ ] **Step 4: ユーザーに報告する**

次をまとめて報告し、push と PR 作成の指示を待つ。
- inventory の結果
- compile の warning 数（基準との比較）
- 対象スイート、quick tier、full tier の結果（基準との比較）
- 変えた 3 つの定義
- 手元の環境での `test-runner-test` の既存の失敗（Rove のレポーター）

PR を作るときは、テンプレートがあればその見出しに沿う。本文には、本文が変わっていないことの証拠（inventory の出力）を貼る。PR を作ったら、memory の `pr-review-loop-with-fable` に従い、新しいエージェントで独立レビューを回す。

---

### Task 4: PR2 のテストを先に書く（RED）（中止）

> 2026-12-09 に中止した。2 つのグローバル `asdf:perform` メソッドの撤廃は、別の設計で扱う（設計書の「範囲外」）。記録のために残している。

**Files:**
- Modify: `tests/phase1-layers-test.lisp`（`test-runner-layer-dependencies` の後ろに deftest を追加）

**Interfaces:**
- Consumes: PR1（ブランチ `refactor/test-runner-split` のコミット）
- Produces: deftest `test-runner-hooks-load-in-the-worker-only`

- [ ] **Step 1: ブランチを切る**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git switch -c refactor/test-runner-worker-hooks refactor/test-runner-split
```

PR1 がすでに main に merge されていれば、`origin/main` から切る。

- [ ] **Step 2: テストを足す**

`lisp-edit-form` で `tests/phase1-layers-test.lisp` に追加する。`form_type` は `deftest`、`form_name` は `test-runner-layer-dependencies`、`operation` は `insert_after`。

```lisp
(deftest test-runner-hooks-load-in-the-worker-only
  (let ((hooks "cl-mcp/src/worker/test-runner-hooks"))
    (ok (asdf:find-system hooks nil) "the worker-only hooks module exists")
    (ok (member hooks (%system-dependencies "cl-mcp/worker") :test #'equal)
        "a worker loads the ASDF hooks")
    (dolist (system '("cl-mcp" "cl-mcp/server" "cl-mcp/src/test-runner-core"))
      (testing system
        (ok (not (member hooks (%system-dependencies system) :test #'equal))
            "the parent, a shared image and the test runner do not")))))
```

- [ ] **Step 3: RED を確かめる**

```bash
cd /tmp/trsplit
c=$(./snapshot.sh tests/phase1-layers-test.lisp)
./verify.sh $c suite phase1-layers-test
```

Expected: `FAILED=("cl-mcp/tests/phase1-layers-test")`。`the worker-only hooks module exists` と `a worker loads the ASDF hooks` が ×、それ以外は ✓。

---

### Task 5: フックを worker 専用にする（GREEN）（中止）

> 2026-12-09 に中止した。2 つのグローバル `asdf:perform` メソッドの撤廃は、別の設計で扱う（設計書の「範囲外」）。記録のために残している。

**Files:**
- Create: `src/worker/test-runner-hooks.lisp`
- Modify: `src/test-runner/rove.lisp`、`src/worker/main.lisp`、`tests/test-runner-test.lisp`、`docs/tools.md`

**Interfaces:**
- Consumes: `cl-mcp/src/test-runner/rove` の `%registered-rove-tests`、`%rove-key-files-by-source`、`*rove-test-source-files*`
- Produces: パッケージ `cl-mcp/src/worker/test-runner-hooks`（export なし。読み込みの副作用として 2 つのメソッドを定義する）

- [ ] **Step 1: 移動スクリプトを実行する**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
python3 -I /tmp/trsplit/hooks.py .
git diff --stat
```

Expected: `moved :after method (10 lines)` と `moved :around method (19 lines)`。変わるのは `src/test-runner/rove.lisp`、`src/worker/main.lisp`、`tests/test-runner-test.lisp` で、`src/worker/test-runner-hooks.lisp` が新しくできる。

- [ ] **Step 2: メソッドが原文のまま移ったことを確かめる**

```bash
python3 -I -c "
import subprocess
old = subprocess.run(['git', 'show', 'HEAD:src/test-runner/rove.lisp'],
                     capture_output=True, text=True, check=True).stdout
new = open('src/worker/test-runner-hooks.lisp').read()
rove = open('src/test-runner/rove.lisp').read()
for head in ('(defmethod asdf:perform :after', '(defmethod asdf:perform :around'):
    i = old.index(head); j = old.index('\n\n', i)
    print(head, 'verbatim' if old[i:j] in new else 'CHANGED',
          '/ gone from rove.lisp' if head not in rove else '/ STILL IN rove.lisp')
"
```

Expected: 2 行とも `verbatim / gone from rove.lisp`。

- [ ] **Step 3: docstring の 1 文を直す**

`src/test-runner/rove.lisp` の `%rove-key-files-by-source` の docstring にある次の文を直す。親プロセスはこのパッケージを知らないので `lisp-patch-form` が読めない可能性が高い。そのため、この 1 か所だけ text Edit を使い、Step 5 の mallet で構文を確かめる。

- 旧: `loads (the PERFORM method below), so whatever calls Rove next -- run-tests, a`
- 新: `loads (the PERFORM method in src/worker/test-runner-hooks.lisp, in a worker), so whatever calls Rove next -- run-tests, a`

直した後に `grep -n 'test-runner-hooks.lisp, in a worker' src/test-runner/rove.lisp` で 1 行出ることを確かめる。行が 100 桁を超えたら、その後ろの語を次の行へ送って 100 桁以内にする。

- [ ] **Step 4: docs/tools.md に inline の制限を書く**

Edit ツールで、`run-tests` の節の次の行の直後に 1 行足す。

- 既存の行: `  An out-of-system test makes the selection `unresolved` before any selected test runs.`
- 足す行: `  Without the worker pool, a test compiled by an `asdf:load-system` run inside `repl-eval` carries `repl-eval` as its file, so selecting it reports `unresolved` until its file is compiled again; load test systems with `load-system` or let `run-tests` load them.`

- [ ] **Step 5: lint と GREEN**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
mallet *.lisp ext/*.lisp ext/*/*.lisp src/*.lisp src/*/*.lisp \
  tests/*.lisp tests/{fixtures,tools,utils}/*.lisp \
  specs/*.lisp specs/{tools,utils}/*.lisp scripts/*.lisp
cd /tmp/trsplit
c=$(./snapshot.sh src/worker/test-runner-hooks.lisp src/test-runner/rove.lisp \
      src/worker/main.lisp tests/test-runner-test.lisp tests/phase1-layers-test.lisp docs/tools.md)
./verify.sh $c compile
./verify.sh $c suite phase1-layers-test test-runner-protocol-test
./verify.sh $c suite test-runner-test
./verify.sh $c suite test-runner-deadline-test worker-fasl-cache-test
```

Expected:
- mallet は `✓ No problems found.`
- `compile` は `VERIFY-OK ..., 7 warnings` で、内容は基準と同じ。`cl-mcp/src/worker/main` も読み込むので、新しいモジュールもここでコンパイルされる。
- 2 本目は `FAILED=NIL`。
- 3 本目は、Task 2 Step 5 の 3 本目と同じ止まり方をする（手元の既存の問題）。`run-tests-proves-the-source-of-selected-rove-tests` は 1053 行目で、止まる場所（113〜118 行目）より後ろにあり、手元では実行されない。このテストの判定は PR の CI で行う。
- 4 本目は `FAILED=NIL`。

- [ ] **Step 6: コミット**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git add src/worker/test-runner-hooks.lisp src/test-runner/rove.lisp src/worker/main.lisp \
  tests/test-runner-test.lisp tests/phase1-layers-test.lisp docs/tools.md
git status --short
git commit -F - <<'EOF'
test-runner: load the ASDF hooks in workers only

Two methods on asdf:perform for every Lisp source file re-key Rove's file
table and record the file that defined each Rove test.  They lived in the
test runner, which the parent process loads too, so a parent or an image
shared with SLIME/Sly ran them on every file its user loaded.  They move
unchanged to src/worker/test-runner-hooks.lisp, which only the worker's
entry point loads; phase1-layers-test checks that the parent never does.

Without the worker pool, a test compiled inside repl-eval is now placed by
the file name repl-eval gives it; docs/tools.md says so.

Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>
EOF
```

---

### Task 6: PR2 の全体検証（中止）

> 2026-12-09 に中止した。2 つのグローバル `asdf:perform` メソッドの撤廃は、別の設計で扱う（設計書の「範囲外」）。記録のために残している。

**Files:** なし（検証のみ）

**Interfaces:**
- Consumes: Task 5 のコミット
- Produces: PR2 のブランチ `refactor/test-runner-worker-hooks`（push と PR はユーザーの指示があってから）

- [ ] **Step 1: quick tier と full tier**

```bash
cd /tmp/trsplit
./verify.sh refactor/test-runner-worker-hooks quick-except test-runner-test > pr2-quick.txt 2>&1; tail -4 pr2-quick.txt
./verify.sh refactor/test-runner-worker-hooks full-except test-runner-test  > pr2-full.txt  2>&1; tail -4 pr2-full.txt
```

Expected: どちらも PR1 の `pr1-quick.txt` / `pr1-full.txt` と同じ結果。full tier では worker が実際に起動するので、worker 側でフックが読み込まれない不具合があれば、ここで process tier のスイート（worker の run-tests）が落ちる。`test-runner-test`（`run-tests-proves-the-source-of-selected-rove-tests` を含む）は PR の CI で確かめる。

- [ ] **Step 2: ユーザーに報告する**

結果を Task 3 Step 4 と同じ形でまとめ、push と PR の指示を待つ。PR2 は PR1 の上に積んだブランチなので、PR1 が merge される前に作るなら base を `refactor/test-runner-split` にする。

---

### Task 7: モジュールを 10 にまとめ直す

**Files:**
- Delete: `src/test-runner/output.lisp`、`src/test-runner/deadline.lisp`、`src/test-runner/selection.lisp`
- Modify: `src/test-runner/*.lisp`（`split2.py` が作り直す）、`src/test-runner-core.lisp`、`tests/test-runner-test.lisp`、`tests/project-scaffold-test.lisp`、`tests/phase1-layers-test.lisp`
- 変わらないはずのもの: `src/utils/deadline.lisp`、`src/proxy.lisp`、`src/worker/handlers.lisp`（作り直した結果が HEAD と同じになる）

**Interfaces:**
- Consumes: ブランチ `refactor/test-runner-split` の HEAD `d6ff6df`（その下に分割のコミット `0f6b239`）
- Produces: 10 モジュール。`printing`、`result`（`output` を含む）、`detection`、`protocol`（`selection` を含む）、`reload`、`asdf-fallback`、`rove-report`、`rove`、`prove`、`fiveam`。窓口 `test-runner-core` は `call-with-test-run-deadline` を自分で定義する。窓口が再 export する 4 つの名前（`*test-debug-output*`、`*max-test-output-length*`、`make-timeout-result`、`*load-lock-wrapper*`）は、元のパッケージでも export される。

- [ ] **Step 1: 分割前の状態に戻し、split2.py で作り直す**

まず、分割を作った 6 ファイルを `79c010f` の内容に戻し、`src/test-runner/` を消す。そのうえで `split2.py` を実行する。`git restore` には `--worktree` だけを付け、index には触れない。ほかのパス（ユーザーの未コミットの変更）は指定しない。

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git restore --source=79c010f --worktree -- src/test-runner-core.lisp src/utils/deadline.lisp \
  src/proxy.lisp src/worker/handlers.lisp tests/test-runner-test.lisp tests/project-scaffold-test.lisp
rm -r src/test-runner
python3 -I /tmp/trsplit/split2.py .
ls src/test-runner
git diff --stat -- src/utils/deadline.lisp src/proxy.lisp src/worker/handlers.lisp
```

Expected:
- `rewrote tests/test-runner-test.lisp`、`rewrote tests/project-scaffold-test.lisp` と、10 モジュールと `core` の行数が出る（`protocol` 109、`result` 366、`core` 135 前後）。
- `ls` には 10 ファイルが並ぶ。
- 最後の `git diff --stat` は空になる（3 ファイルとも HEAD と同じに作り直される）。

- [ ] **Step 2: 層のテストの一覧を直す**

`lisp-patch-form` で `tests/phase1-layers-test.lisp` を直す。`form_type` は `deftest`、`form_name` は `test-runner-layer-dependencies`。

- `old_text`: `(shared '("cl-mcp/src/test-runner/protocol" "cl-mcp/src/test-runner/selection"`
- `new_text`: `(shared '("cl-mcp/src/test-runner/protocol" "cl-mcp/src/test-runner/printing"`

- [ ] **Step 3: 本文が変わっていないことと lint**

```bash
python3 -I /tmp/trsplit/inventory.py /tmp/trsplit/before.lisp \
  --baseline /tmp/trsplit/deadline-before.lisp -- \
  src/test-runner/*.lisp src/test-runner-core.lisp src/utils/deadline.lisp
mallet *.lisp ext/*.lisp ext/*/*.lisp src/*.lisp src/*/*.lisp \
  tests/*.lisp tests/{fixtures,tools,utils}/*.lisp \
  specs/*.lisp specs/{tools,utils}/*.lisp scripts/*.lisp
grep -rn 'test-runner/\(output\|deadline\|selection\)' src tests tests.lisp || echo "no stale module names"
```

Expected: `original forms: 137; moved verbatim: 134`、`CHANGED %ensure-system-loaded, %registered-test-names, run-tests`、`INVENTORY-OK`、mallet は `✓ No problems found.`、最後は `no stale module names`。

- [ ] **Step 4: 検証（スナップショット）**

```bash
cd /tmp/trsplit
c=$(./snapshot.sh src/test-runner src/test-runner-core.lisp src/utils/deadline.lisp src/proxy.lisp \
      src/worker/handlers.lisp tests/test-runner-test.lisp tests/project-scaffold-test.lisp \
      tests/phase1-layers-test.lisp)
echo $c > pr1b-snapshot.txt
./verify.sh $c compile
./verify.sh $c suite test-runner-protocol-test phase1-layers-test
./verify.sh $c pertest test-runner-test
./verify.sh $c suite test-runner-deadline-test project-scaffold-test
```

Expected:
- `compile` は `VERIFY-OK ..., 7 warnings` で、7 件すべてが `COPY-STYLE-WARNING`。内容は `baseline.txt` と同じ。
- 2 本目は `FAILED=NIL`。
- 3 本目は `/tmp/trsplit/baseline-pertest.txt` と同じ。`PERTEST total=104 failed=3 errored=3` で、`PERTEST-FAILED` 3 件と `PERTEST-ERRORED` 3 件の名前も一致すること。
- 4 本目は基準と同じ `FAILED=("cl-mcp/tests/project-scaffold-test")`（`SCAFFOLD-TOOL-RESPONSE-SHAPE`、分割前からの失敗）。

一致しなければ先へ進まず、どのテストが違うかを報告する。

- [ ] **Step 5: コミット**

```bash
cd /home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
git add -A -- src/test-runner src/test-runner-core.lisp src/utils/deadline.lisp src/proxy.lisp \
  src/worker/handlers.lisp tests/test-runner-test.lisp tests/project-scaffold-test.lisp \
  tests/phase1-layers-test.lisp
git status --short   # ユーザーの無関係な変更が stage されていないことを確かめる
git commit -F - <<'EOF'
test-runner: merge the three smallest modules

Review found thirteen modules too fine for their size.  Output capture joins
result, test-name resolution joins the protocol it resolves through, and
call-with-test-run-deadline, a thin wrapper only the facade re-exports, moves
into the facade.  The modules are regenerated from the original file, so every
form is still the original text apart from the three definitions the split
changed.  The names the facade re-exports are now exported by their home
packages too.

Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>
EOF
```

---

### Task 8: PR1 の検証（改訂版）

**Files:**
- Modify: `CLAUDE.md`（Task 3 の行を、まとめ直した構成に合わせる。必要なときだけ）

**Interfaces:**
- Consumes: Task 7 のコミット、Task 3 が取った `origin/main` の full tier の基準値（`/tmp/trsplit/baseline-full.txt`）
- Produces: push と PR の準備ができたブランチ（push と PR はユーザーの指示があってから）

- [ ] **Step 1: CLAUDE.md の行を確かめる**

`d6ff6df` が足した Tests 行は `src/test-runner/` と `src/test-runner/protocol.lisp` を挙げているだけなので、まとめ直した後もそのまま正しいはずである。`grep -n 'src/test-runner/' CLAUDE.md` で確かめ、存在しないモジュール名を挙げていたら Edit ツールで直してコミットする。

- [ ] **Step 2: quick tier と full tier（test-runner-test を除く）**

1 本ずつ、裏で実行する。full tier は worker を起動するので 20 分以上かかることがある。

```bash
cd /tmp/trsplit
./verify.sh refactor/test-runner-split quick-except test-runner-test > pr1-quick.txt 2>&1; tail -4 pr1-quick.txt
./verify.sh refactor/test-runner-split full-except test-runner-test > pr1-full.txt 2>&1; tail -4 pr1-full.txt
```

Expected:
- quick は `SUITES=82`（基準の 81 に `test-runner-protocol-test` が 1 本加わる）で、`FAILED=NIL`。
- full は `baseline-full.txt` と同じ結果。スイート数は基準より 1 多い。
- 違いがあれば、そのスイートを `verify.sh <ref> suite <名前>` で分割の前後について回して比べる。

- [ ] **Step 3: 報告**

次をまとめて、コントローラに返す。
- inventory の結果
- compile の warning
- pertest の比較
- quick と full の比較
- 変えた 3 つの定義

push と PR の作成はしない。


## 付録

付録のスクリプトは `/tmp/trsplit/` に置いて使う（コミットしない）。どれも計画作成時に、HEAD `79c010f` のコピーで動作を確かめてある。

### 付録 A（13 モジュール版、付録 F に置き換え）: `/tmp/trsplit/split.py` — test-runner-core.lisp を 13 モジュールへ分ける（Task 2）

````python
#!/usr/bin/env python3
"""Split src/test-runner-core.lisp into src/test-runner/*.lisp.

Usage: python3 -I split.py ROOT

ROOT is a cl-mcp checkout whose src/test-runner-core.lisp is still the
3162-line original.  Every top-level form is moved verbatim, together with
the comment lines written just above it.  Only the replacements listed in
REPLACEMENTS change text, and each must match exactly once.  The script
refuses to run when the original's form starts differ from FORM_STARTS.
"""
import collections
import os
import re
import sys

ROOT = sys.argv[1]
CORE = os.path.join(ROOT, 'src/test-runner-core.lisp')
OUT = os.path.join(ROOT, 'src/test-runner')

# Line where each top-level form of the original starts (defpackage = 5,
# in-package = 50).
FORM_STARTS = [
    5, 50, 52, 58, 62, 71, 77, 96, 104, 126, 169, 175, 185, 199, 208, 235, 256,
    266, 271, 282, 292, 296, 313, 323, 331, 343, 355, 358, 369, 374, 382, 440,
    492, 591, 605, 616, 671, 694, 700, 724, 736, 772, 804, 817, 828, 862, 877,
    888, 908, 939, 952, 968, 971, 974, 991, 997, 1005, 1019, 1028, 1050, 1135,
    1162, 1200, 1236, 1258, 1291, 1346, 1354, 1369, 1378, 1403, 1438, 1485,
    1488, 1494, 1510, 1516, 1661, 1666, 1673, 1703, 1737, 1763, 1771, 1792,
    1862, 1866, 1880, 1918, 1929, 1934, 1954, 2109, 2178, 2183, 2191, 2200,
    2213, 2219, 2240, 2323, 2340, 2378, 2388, 2433, 2453, 2465, 2509, 2538,
    2560, 2565, 2571, 2576, 2592, 2611, 2621, 2625, 2652, 2670, 2683, 2700,
    2722, 2733, 2749, 2774, 2786, 2836, 2842, 2854, 2860, 2876, 2910, 2922,
    2932, 2942, 3015, 3055, 3061, 3077]

# Module -> (one-line purpose, form start lines in original order).
MODULES = collections.OrderedDict([
    ('output', ('Output capture shared by the test framework backends.',
                [52, 58, 77])),
    ('printing', ('Printing a failure\'s values within character, depth and stack limits.',
                  [256, 266, 271, 282, 292, 296, 313, 323, 331, 343, 355, 358,
                   369, 374, 382, 440, 492, 591])),
    ('result', ('Test result and failure-detail tables, and the results for runs that never ran.',
                [235, 605, 616, 671, 968, 971, 974, 991, 997, 1005, 1019, 1028,
                 1050, 1135, 1162])),
    ('detection', ('The test frameworks an ASDF system declares, directly or transitively.',
                   [96, 104, 126, 169, 175, 185, 199])),
    ('deadline', ('Running a test run on its own thread under a deadline.',
                  [1258])),
    ('protocol', ('The operations RUN-TESTS and the reload ask of each test framework backend.',
                  [])),
    ('selection', ('Resolving TEST and TESTS names against a framework\'s registered tests.',
                   [877, 888, 908, 939, 2836])),
    ('reload', ('Force-reloading a test system and knowing which files and packages a reload touches.',
                [62, 71, 1291, 1346, 1354, 1369, 1378, 1485, 1488, 1494, 1510,
                 1516, 1866, 2670, 2700, 2733, 2749, 2774])),
    ('asdf-fallback', ('Running a system\'s tests through ASDF:TEST-SYSTEM when no framework backend applies.',
                       [2109])),
    ('rove-report', ('Failure details and tallies read from Rove\'s results.',
                     [694, 700, 724, 736, 772, 804, 817, 828, 1661, 1666, 1673,
                      1703, 1737])),
    ('rove', ('The Rove backend.',
              [862, 1403, 1438, 1763, 1771, 1792, 1862, 1880, 1918, 1929, 1934,
               1954, 3061])),
    ('prove', ('The prove backend.',
               [2178, 2183, 2191, 2200, 2213, 2219, 2240])),
    ('fiveam', ('The FiveAM backend.',
                [2323, 2340, 2378, 2388, 2433, 2453, 2465, 2509, 2538, 2560,
                 2565, 2571, 2576, 2592, 2611, 2621, 2625, 2652, 2683, 2722,
                 2786, 2842, 2854, 2860, 2876, 2910, 2922, 2932, 2942, 3015,
                 3055])),
])
CORE_FORMS = [208, 952, 3077]
DEADLINE_FORMS = [1200, 1236]   # appended to src/utils/deadline.lisp

# (form start, old text, new text): the only text that changes.
REPLACEMENTS = [
    (1516,
     "                (ignore-errors\n"
     "                  (%fiveam-purge-ghost-tests (cons system-name sub-systems)))\n",
     "                (dolist (framework *test-backends*)\n"
     "                  (ignore-errors\n"
     "                    (backend-forget-before-clear framework (cons system-name sub-systems))))\n"),
    (1516,
     "                (ignore-errors (%rove-purge-ghost-suites system-name))))\n",
     "                (dolist (framework *test-backends*)\n"
     "                  (ignore-errors (backend-forget-after-asd-reload framework system-name)))))\n"),
    (877,
     "  (ecase framework\n"
     "    (:rove (or (%registered-rove-tests) (make-hash-table :test 'eq)))\n"
     "    (:fiveam\n"
     "     (let ((registered (make-hash-table :test 'eq)))\n"
     "       (dolist (name (uiop:symbol-call :fiveam :test-names))\n"
     "         (when (and (symbolp name) (uiop:symbol-call :fiveam :get-test name))\n"
     "           (setf (gethash name registered) t)))\n"
     "       registered))))",
     "  (ecase framework\n"
     "    ((:rove :fiveam) (backend-registered-tests framework))))"),
    (3077,
     None,  # the CASE block, replaced by RUN_TESTS_DISPATCH below
     None),
]

RUN_TESTS_DISPATCH = """\
        (let ((library (case fw (:rove "Rove") (:fiveam "FiveAM"))))
          (cond
            ((and library (not (find-package fw)))
             (when selective-requested-p
               (error
                "Selective test execution with TEST/TESTS requires ~A for system ~A"
                library system-name))
             (log-event :warn "test.runner" "message"
                        (format nil "~A not loaded, using ASDF fallback" library))
             (run-asdf-fallback system-name))
            (selective-requested-p
             (backend-run-selected fw system-name test tests))
            (t
             (backend-run-system fw system-name)))))
"""

PROTOCOL_FORMS = """\
(defparameter *test-backends* '(:rove :fiveam :prove :asdf)
  "The framework keywords whose reload hooks %ENSURE-SYSTEM-LOADED calls, in order.")

(defgeneric backend-run-system (framework system-name)
  (:documentation "Run every test of SYSTEM-NAME with FRAMEWORK and return the result table."))

(defgeneric backend-run-selected (framework system-name test tests)
  (:documentation "Run only TEST, a name, or TESTS, a list of names, of SYSTEM-NAME with
FRAMEWORK and return the result table.  A framework without a method cannot
select tests.")
  (:method (framework system-name test tests)
    (declare (ignore framework system-name test tests))
    (error "Selective test execution is currently supported only with Rove")))

(defgeneric backend-registered-tests (framework)
  (:documentation "Return an EQ hash table whose keys are the test names FRAMEWORK can run.")
  (:method (framework)
    (declare (ignore framework))
    nil))

(defgeneric backend-forget-before-clear (framework system-names)
  (:documentation "Forget FRAMEWORK's tests made by the files a reload of SYSTEM-NAMES will
load again.  Called before ASDF:CLEAR-SYSTEM, while those systems are still
registered.")
  (:method (framework system-names)
    (declare (ignore framework system-names))
    nil))

(defgeneric backend-forget-after-asd-reload (framework system-name)
  (:documentation "Forget FRAMEWORK's tests made by the files ASDF's new plan for SYSTEM-NAME
will load.  Called after the system's .asd has been read again.")
  (:method (framework system-name)
    (declare (ignore framework system-name))
    nil))
"""

METHODS = {
    'rove': """\
(defmethod backend-run-system ((framework (eql :rove)) system-name)
  (run-rove-tests system-name))

(defmethod backend-run-selected ((framework (eql :rove)) system-name test tests)
  (run-rove-selected-tests (%select-rove-tests system-name test tests)))

(defmethod backend-registered-tests ((framework (eql :rove)))
  (or (%registered-rove-tests) (make-hash-table :test 'eq)))

(defmethod backend-forget-after-asd-reload ((framework (eql :rove)) system-name)
  (%rove-purge-ghost-suites system-name))
""",
    'fiveam': """\
(defmethod backend-run-system ((framework (eql :fiveam)) system-name)
  (run-fiveam-tests system-name))

(defmethod backend-run-selected ((framework (eql :fiveam)) system-name test tests)
  (declare (ignore system-name))
  (run-fiveam-selected-tests (%selected-test-symbols test tests framework)))

(defmethod backend-registered-tests ((framework (eql :fiveam)))
  (let ((registered (make-hash-table :test 'eq)))
    (dolist (name (uiop:symbol-call :fiveam :test-names))
      (when (and (symbolp name) (uiop:symbol-call :fiveam :get-test name))
        (setf (gethash name registered) t)))
    registered))

(defmethod backend-forget-before-clear ((framework (eql :fiveam)) system-names)
  (%fiveam-purge-ghost-tests system-names))
""",
    'prove': """\
(defmethod backend-run-system ((framework (eql :prove)) system-name)
  (run-prove-tests system-name))
""",
    'asdf-fallback': """\
(defmethod backend-run-system (framework system-name)
  (declare (ignore framework))
  (run-asdf-fallback system-name))
""",
}

# The symbols the facade keeps exporting, and where each now lives.
FACADE_EXPORTS = [
    ('run-tests', 'core'), ('detect-test-framework', 'core'),
    ('make-load-failure-result', 'result'), ('make-timeout-result', 'result'),
    ('coerce-timeout-seconds', 'utils/deadline'),
    ('call-with-test-run-deadline', 'deadline'),
    ('*test-debug-output*', 'output'), ('*load-lock-wrapper*', 'reload'),
    ('*max-test-output-length*', 'output')]


def fail(message):
    sys.exit('split.py: ' + message)


lines = open(CORE, encoding='utf-8').read().split('\n')
if len(lines) < 3162 or not lines[4].startswith('(defpackage #:cl-mcp/src/test-runner-core'):
    fail('src/test-runner-core.lisp is not the original; refusing to split it again')
for start in FORM_STARTS:
    if not lines[start - 1].startswith('('):
        fail(f'line {start} does not start a top-level form')


def is_comment_or_blank(line):
    return line.strip() == '' or line.lstrip().startswith(';')


# Slice the file into forms; comment lines just above a form go with it.
forms = {}
for i, start in enumerate(FORM_STARTS):
    end = FORM_STARTS[i + 1] - 1 if i + 1 < len(FORM_STARTS) else len(lines)
    body = lines[start - 1:end]
    while body and is_comment_or_blank(body[-1]):
        body.pop()
    forms[start] = body
leading = {}
for i, start in enumerate(FORM_STARTS):
    prev_end = FORM_STARTS[i - 1] - 1 + len(forms[FORM_STARTS[i - 1]]) if i else 0
    block = lines[prev_end:start - 1]
    while block and block[0].strip() == '':
        block.pop(0)
    leading[start] = block


def form_text(start):
    text = '\n'.join(leading[start] + forms[start])
    return text


texts = {s: form_text(s) for s in FORM_STARTS}

for start, old, new in REPLACEMENTS:
    if old is None:
        text = texts[start]
        begin = text.find('        (case fw\n')
        stop = text.find('    (test-resolution-error (e)')
        if begin < 0 or stop < 0 or text.count('        (case fw\n') != 1:
            fail('run-tests dispatch block not found exactly once')
        texts[start] = text[:begin] + RUN_TESTS_DISPATCH + text[stop:]
        continue
    if texts[start].count(old) != 1:
        fail(f'replacement in form {start} matched {texts[start].count(old)} times')
    texts[start] = texts[start].replace(old, new)

placed = [s for _, (_, ss) in MODULES.items() for s in ss] + CORE_FORMS + DEADLINE_FORMS
missing = sorted(set(FORM_STARTS) - set(placed) - {5, 50})
doubled = sorted(s for s, n in collections.Counter(placed).items() if n > 1)
if missing or doubled:
    fail(f'forms not placed: {missing}; placed twice: {doubled}')

# Imports of the original package, by home package.
defpackage = '\n'.join(forms[5])
external = collections.OrderedDict()
for m in re.finditer(r'\(:import-from #:(\S+)((?:\s+#:[^\s()]+)+)\)', defpackage):
    external[m.group(1)] = re.findall(r'#:([^\s()]+)', m.group(2))

module_text = collections.OrderedDict()
for name, (_, starts) in MODULES.items():
    parts = [texts[s] for s in starts]
    if name == 'protocol':
        parts = [PROTOCOL_FORMS.rstrip('\n')]
    if name in METHODS:
        parts.append(METHODS[name].rstrip('\n'))
    module_text[name] = '\n\n'.join(parts)
module_text['core'] = '\n\n'.join(texts[s] for s in CORE_FORMS)

TOKEN = re.compile(r"[^\s()'`,#\"|;]+")


def code_tokens(text):
    text = re.sub(r'"(?:\\.|[^"\\])*"', '', text)
    text = re.sub(r';[^\n]*', '', text)
    return set(t.lower() for t in TOKEN.findall(text))


DEFINER = re.compile(r'^\((?:defun|defmacro|defvar|defparameter|defclass|define-condition|defgeneric)\s+([^\s()]+)', re.M)
defined_in = {}
for name, text in module_text.items():
    for sym in DEFINER.findall(text):
        defined_in.setdefault(sym.lower(), name)
for start in DEADLINE_FORMS:
    for sym in DEFINER.findall(texts[start]):
        defined_in[sym.lower()] = 'utils/deadline'

uses = {}
for name, text in module_text.items():
    tokens = code_tokens(text)
    own = {s for s, home in defined_in.items() if home == name}
    deps = collections.defaultdict(list)
    for sym, home in defined_in.items():
        if home != name and sym in tokens and sym not in own:
            deps[home].append(sym)
    uses[name] = deps

exports = collections.defaultdict(set)
for name, deps in uses.items():
    for home, syms in deps.items():
        exports[home].update(syms)

LAYER = {'output': 0, 'printing': 0, 'protocol': 0, 'utils/deadline': 0,
         'result': 1, 'detection': 1, 'deadline': 2, 'selection': 2,
         'reload': 2, 'asdf-fallback': 3, 'rove-report': 3, 'rove': 4,
         'prove': 4, 'fiveam': 4, 'core': 5}
BACKENDS = {'rove', 'prove', 'fiveam'}
for name, deps in uses.items():
    for home in deps:
        if LAYER[home] >= LAYER[name] and not (home == 'rove-report' and name == 'rove'):
            fail(f'{name} would import {home} ({", ".join(sorted(deps[home]))})')
        if name in BACKENDS and home in BACKENDS:
            fail(f'backend {name} would import backend {home}')


def package(name):
    if name == 'core':
        return 'cl-mcp/src/test-runner-core'
    if name == 'utils/deadline':
        return 'cl-mcp/src/utils/deadline'
    return 'cl-mcp/src/test-runner/' + name


def import_clause(pkg, syms):
    syms = sorted(set(syms))
    return ('  (:import-from #:' + pkg + '\n' +
            '\n'.join('                #:' + s for s in syms) + ')')


def defpackage_for(name, purpose):
    tokens = code_tokens(module_text[name])
    clauses = ['  (:use #:cl)']
    if name == 'core':
        clauses.append('  (:documentation "Run tests with RUN-TESTS; the names other modules import from the test runner.")')
    for pkg, syms in external.items():
        used = [s for s in syms if s.lower() in tokens]
        if used:
            clauses.append(import_clause(pkg, used))
    deps = dict(uses[name])
    if name == 'core':
        for sym, home in FACADE_EXPORTS:
            if home != 'core':
                deps.setdefault(home, []).append(sym)
    for home in sorted(deps, key=lambda h: (LAYER[h], h)):
        clauses.append(import_clause(package(home), deps[home]))
    if name == 'core':
        # Loaded for their methods on the protocol: RUN-TESTS reaches every
        # backend through the generic functions only.
        clauses.append('  ;; Every backend, for its methods on the protocol.')
        for backend in ('asdf-fallback', 'fiveam', 'prove', 'rove'):
            if backend not in deps:
                clauses.append('  (:import-from #:' + package(backend) + ')')
    if name == 'core':
        out = [s for s, _ in FACADE_EXPORTS]
    else:
        out = sorted(exports[name])
    if out:
        clauses.append('  (:export ' + '\n           '.join('#:' + s for s in out) + ')')
    return '(defpackage #:' + package(name) + '\n' + '\n'.join(clauses) + ')'


os.makedirs(OUT, exist_ok=True)
for name, (purpose, _) in MODULES.items():
    path = os.path.join(OUT, name + '.lisp')
    header = f';;;; src/test-runner/{name}.lisp\n;;;;\n;;;; {purpose}\n'
    body = (header + '\n' + defpackage_for(name, purpose) + '\n\n' +
            f'(in-package #:{package(name)})\n\n' + module_text[name] + '\n')
    open(path, 'w', encoding='utf-8').write(body)

core_header = (';;;; src/test-runner-core.lisp\n;;;;\n'
               ';;;; Entry point of the test runner.  Each framework backend lives in\n'
               ';;;; src/test-runner/; this package keeps the names other modules import.\n')
open(CORE, 'w', encoding='utf-8').write(
    core_header + '\n' + defpackage_for('core', None) + '\n\n' +
    '(in-package #:cl-mcp/src/test-runner-core)\n\n' + module_text['core'] + '\n')

# coerce-timeout-seconds and %parse-plain-decimal join src/utils/deadline.lisp.
deadline_path = os.path.join(ROOT, 'src/utils/deadline.lisp')
deadline = open(deadline_path, encoding='utf-8').read()
anchor = '  (:export #:call-with-deadline-thread\n'
if deadline.count(anchor) != 1:
    fail('utils/deadline export anchor not found exactly once')
deadline = deadline.replace(anchor, anchor + '           #:coerce-timeout-seconds\n')
deadline = deadline.rstrip('\n') + '\n\n' + '\n\n'.join(texts[s] for s in DEADLINE_FORMS) + '\n'
open(deadline_path, 'w', encoding='utf-8').write(deadline)

# Importers of coerce-timeout-seconds take it from its new home.
edits = [
    ('src/proxy.lisp',
     '  (:import-from #:cl-mcp/src/test-runner-core\n                #:coerce-timeout-seconds)\n',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:coerce-timeout-seconds)\n'),
    ('src/worker/handlers.lisp',
     '                #:call-with-test-run-deadline\n                #:coerce-timeout-seconds\n                #:make-timeout-result\n                #:*load-lock-wrapper*)\n',
     '                #:call-with-test-run-deadline\n                #:make-timeout-result\n                #:*load-lock-wrapper*)\n'),
    ('src/worker/handlers.lisp',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:call-with-deadline-thread)\n',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:call-with-deadline-thread\n                #:coerce-timeout-seconds)\n'),
]
for rel, old, new in edits:
    path = os.path.join(ROOT, rel)
    text = open(path, encoding='utf-8').read()
    if text.count(old) != 1:
        fail(f'{rel}: import clause not found exactly once')
    open(path, 'w', encoding='utf-8').write(text.replace(old, new))

# Tests that reach internals with :: name their new home package.
QUALIFIED = re.compile(r'cl-mcp/src/test-runner-core::([^\s()\'`,"]+)')
tests_dir = os.path.join(ROOT, 'tests')
for dirpath, _, files in os.walk(tests_dir):
    for file in files:
        if not file.endswith('.lisp'):
            continue
        path = os.path.join(dirpath, file)
        text = open(path, encoding='utf-8').read()

        def home_of(match):
            sym = match.group(1)
            home = defined_in.get(sym.lower())
            if home is None:
                fail(f'{path}: {sym} has no home module')
            return package(home) + '::' + sym

        new_text = QUALIFIED.sub(home_of, text)
        if new_text != text:
            open(path, 'w', encoding='utf-8').write(new_text)
            print('rewrote', os.path.relpath(path, ROOT))

for name in list(MODULES) + ['core']:
    print(f'{name:14} {len(module_text[name].splitlines()):5} lines  imports '
          + ', '.join(sorted(uses[name])))
````

### 付録 B: `/tmp/trsplit/inventory.py` — 分割の前後でトップレベルフォームを突き合わせる（Task 2）

````python
#!/usr/bin/env python3
"""Check that every top-level form of the original test-runner-core.lisp moved verbatim.

Usage: python3 -I inventory.py ORIGINAL.lisp [--baseline FILE...] -- NEW.lisp...

A form found in a --baseline file (the version of a NEW file from before the
split, such as src/utils/deadline.lisp) is not reported as NEW.

Splits each file into top-level forms with its own scanner (strings, ;
comments, #|...|# comments, #\\ characters and |...| symbols are skipped), so
it does not share split.py's line table.  Prints:
  MISSING  - an original form found in no new file
  DOUBLED  - an original form found more than once
  CHANGED  - original forms that are expected to change, by name
  NEW      - forms in the new files that are not in the original
Exit status is 1 when anything is MISSING or DOUBLED, or when the CHANGED and
NEW names differ from EXPECTED_CHANGED and EXPECTED_NEW.
"""
import collections
import re
import sys

EXPECTED_CHANGED = {'%registered-test-names', '%ensure-system-loaded', 'run-tests'}
EXPECTED_NEW = {
    '%registered-test-names', '%ensure-system-loaded', 'run-tests',
    '*test-backends*', 'backend-run-system', 'backend-run-selected',
    'backend-registered-tests', 'backend-forget-before-clear',
    'backend-forget-after-asd-reload'}


def top_level_forms(text):
    forms, depth, i, start, n = [], 0, 0, None, len(text)
    while i < n:
        c = text[i]
        if c == ';':
            while i < n and text[i] != '\n':
                i += 1
            continue
        if c == '#' and i + 1 < n and text[i + 1] == '|':
            level, i = 1, i + 2
            while i < n and level:
                if text.startswith('|#', i):
                    level, i = level - 1, i + 2
                elif text.startswith('#|', i):
                    level, i = level + 1, i + 2
                else:
                    i += 1
            continue
        if c == '#' and i + 1 < n and text[i + 1] == '\\':
            i += 3
            while i < n and re.match(r'[A-Za-z0-9_-]', text[i]) and text[i - 1].isalnum():
                i += 1
            continue
        if c == '"':
            i += 1
            while i < n and text[i] != '"':
                i += 2 if text[i] == '\\' else 1
            i += 1
            continue
        if c == '|':
            i += 1
            while i < n and text[i] != '|':
                i += 2 if text[i] == '\\' else 1
            i += 1
            continue
        if c == '(':
            if depth == 0:
                start = i
            depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0:
                forms.append(text[start:i + 1])
        i += 1
    if depth != 0:
        sys.exit(f'inventory.py: unbalanced parentheses (depth {depth})')
    return forms


def name_of(form):
    """Return (HEAD, NAME): the definer and the defined name; a method's name
    carries its qualifiers and specializers, e.g. "backend-run-system (eql :rove)"."""
    m = re.match(r'\((\S+)\s+(\([^()]*\)|[^\s()]+)', form)
    if not m:
        return '?', '?'
    head, name = m.group(1).lower(), m.group(2).lower()
    if head == 'defmethod':
        q = re.match(r'\(defmethod\s+\S+\s+((?::\S+\s+)*)\(\s*\(?\s*\S+\s*(\([^()]*\)|[^\s()]*)', form)
        if q:
            name = ' '.join(x for x in (name, q.group(1).strip(), q.group(2)) if x)
    return head, name


args = sys.argv[1:]
original_path = args.pop(0)
baseline_paths, new_paths = [], []
target = new_paths
if args and args[0] == '--baseline':
    args.pop(0)
    split_at = args.index('--')
    baseline_paths, new_paths = args[:split_at], args[split_at + 1:]
else:
    new_paths = args[1:] if args and args[0] == '--' else args
baseline = set()
for path in baseline_paths:
    baseline.update(top_level_forms(open(path, encoding='utf-8').read()))
original_text = open(original_path, encoding='utf-8').read()
original = [f for f in top_level_forms(original_text)
            if not f.startswith(('(defpackage', '(in-package'))]
new = collections.Counter()
for path in new_paths:
    for form in top_level_forms(open(path, encoding='utf-8').read()):
        if not form.startswith(('(defpackage', '(in-package')):
            new[form] += 1

missing, doubled, changed = [], [], set()
for form in original:
    count = new.get(form, 0)
    head, name = name_of(form)
    if count == 0:
        if name in EXPECTED_CHANGED:
            changed.add(name)
        else:
            missing.append(f'{head} {name}')
    elif count > 1:
        doubled.append(f'{head} {name}')
original_set = set(original)
new_names = {name_of(f)[1] for f in new if f not in original_set and f not in baseline}
fresh = {n for n in new_names}

print(f'original forms: {len(original)}; moved verbatim: {len(original) - len(missing) - len(changed)}')
for label, items in (('MISSING', missing), ('DOUBLED', doubled)):
    for item in items:
        print(label, item)
print('CHANGED', ', '.join(sorted(changed)))
print('NEW', ', '.join(sorted(fresh)))
ok = (not missing and not doubled and changed == EXPECTED_CHANGED
      and {n.split()[0] for n in fresh} == EXPECTED_NEW)
print('INVENTORY-OK' if ok else 'INVENTORY-FAILED')
sys.exit(0 if ok else 1)
````

### 付録 C: `/tmp/trsplit/verify.sh` — コミットやスナップショットを、それだけが見える新しい SBCL で検証する

````bash
#!/usr/bin/env bash
# Verify a cl-mcp copy in a fresh SBCL that sees only that copy.
#
#   verify.sh REF compile           load cl-mcp and the worker; count warnings
#   verify.sh REF quick|full        asdf:test-system :cl-mcp in that tier
#   verify.sh REF suite NAME...     rove:run each cl-mcp/tests/NAME
#   verify.sh REF quick-except NAME...  the quick tier's suites but NAME..., in one rove:run
#   verify.sh REF full-except NAME...   the full tier's suites but NAME..., in one rove:run
#   verify.sh REF pertest NAME      each deftest of cl-mcp/tests/NAME in its own rove:run-test
#
# REF is a git ref of the cl-mcp checkout below (or a directory to copy).  Its tree is exported with
# git archive into a new /tmp/trsplit/copy-<mode>-<time>, so uncommitted files in the
# working tree never reach the run.  The last line of the
# log says VERIFY-OK or VERIFY-FAILED / FAILED=(...); the exit code follows it.
set -u
repo=/home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
ref=$1; mode=$2; shift 2
# A fresh directory every run: ASDF keys its FASL cache by source path, and an
# archived file carries its commit time, so a reused path would load the FASL
# compiled from a different tree.
dir=/tmp/trsplit/copy-$mode-$(date +%s%N)
mkdir -p "$dir"
if [ -d "$ref" ]; then cp -a "$ref"/. "$dir"/; else git -C "$repo" archive "$ref" | tar -x -C "$dir"; fi
cd "$dir" || exit 2
# As CI does: CL_SOURCE_REGISTRY puts the copy (and upstream Rove, cloned to
# /tmp/trsplit/rove-upstream) ahead of Quicklisp's local-projects.
export CL_SOURCE_REGISTRY="(:source-registry (:tree \"$dir/\") (:tree \"/tmp/trsplit/rove-upstream/\") :inherit-configuration)"
setup="(format t \"~&COPY ~A~%\" \"$dir\")"
case $mode in
  compile)
    body="(let ((warnings 0)) (handler-case (handler-bind ((warning (lambda (c) (when (and *compile-file-truename* (search \"$dir/\" (namestring *compile-file-truename*))) (incf warnings) (format t \"~&COPY-~A in ~A: ~A~%\" (if (typep c 'style-warning) \"STYLE-WARNING\" \"WARNING\") *compile-file-truename* c))))) (asdf:load-system :cl-mcp) (asdf:load-system \"cl-mcp/src/worker/main\") (format t \"~&VERIFY-OK ~A, ~D warnings~%\" (asdf:system-source-directory :cl-mcp) warnings) (uiop:quit 0)) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1))))"
    ;;
  quick|full)
    export CL_MCP_TEST_TIER=$mode
    body="(handler-case (progn (asdf:test-system :cl-mcp) (format t \"~&VERIFY-OK ~A tier from ~A~%\" \"$mode\" (asdf:system-source-directory :cl-mcp)) (uiop:quit 0)) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1)))"
    ;;
  suite)
    names=""
    for n in "$@"; do names="$names \"cl-mcp/tests/$n\""; done
    body="(handler-case (let ((bad nil)) (dolist (s '($names)) (asdf:load-system s)) (dolist (s '($names)) (unless (uiop:symbol-call :rove :run s) (push s bad))) (format t \"~&FAILED=~S from ~A~%\" bad (asdf:system-source-directory :cl-mcp)) (uiop:quit (if bad 1 0))) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1)))"
    ;;
  quick-except)
    # The quick tier's suites, as cl-mcp/tests lists them, without NAME...: one
    # rove:run over the rest, as the test-op does.
    names=""
    for n in "$@"; do names="$names \"cl-mcp/tests/$n\""; done
    body="(handler-case (progn (asdf:load-system \"cl-mcp/tests\") (let* ((skip '($names)) (suites (remove-if (lambda (d) (or (not (stringp d)) (not (uiop:string-prefix-p \"cl-mcp/tests/\" d)) (member d skip :test (function equal)))) (asdf:system-depends-on (asdf:find-system \"cl-mcp/tests\")))) (passed (uiop:symbol-call :rove :run suites))) (format t \"~&SUITES=~D skipped=~S~%FAILED=~S from ~A~%\" (length suites) skip (if passed nil :some) (asdf:system-source-directory :cl-mcp)) (uiop:quit (if passed 0 1)))) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1)))"
    ;;
  full-except)
    # The full tier's suites (the quick ones, then *process-tier-suites*
    # through %full-process-tier-suites) without NAME..., in one rove:run.
    names=""
    for n in "$@"; do names="$names \"cl-mcp/tests/$n\""; done
    body="(handler-case (progn (asdf:load-system \"cl-mcp/tests\") (let* ((skip '($names)) (quick (remove-if (lambda (d) (or (not (stringp d)) (not (uiop:string-prefix-p \"cl-mcp/tests/\" d)))) (asdf:system-depends-on (asdf:find-system \"cl-mcp/tests\")))) (process (uiop:symbol-call \"CL-MCP/TESTS\" \"%FULL-PROCESS-TIER-SUITES\")) (suites (remove-if (lambda (d) (member d skip :test (function equal))) (append quick process)))) (dolist (s process) (asdf:load-system s)) (let ((passed (uiop:symbol-call :rove :run suites))) (format t \"~&SUITES=~D skipped=~S~%FAILED=~S from ~A~%\" (length suites) skip (if passed nil :some) (asdf:system-source-directory :cl-mcp)) (uiop:quit (if passed 0 1))))) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1)))"
    ;;
  pertest)
    # Every deftest of cl-mcp/tests/NAME in its own rove:run-test call, so one
    # test that leaves Rove's reporter in a bad state (as test-runner-test does
    # locally) cannot stop the rest.  Prints the failed and errored names.
    pkg=$(echo "cl-mcp/tests/$1" | tr a-z A-Z)
    body="(handler-case (progn (asdf:load-system \"cl-mcp/tests/$1\") (let* ((suite (uiop:symbol-call :rove/core/suite/package :find-suite (find-package \"$pkg\"))) (tests (uiop:symbol-call :rove/core/suite/package :suite-tests suite)) (failed '()) (errored '())) (dolist (name tests) (handler-case (unless (uiop:symbol-call :rove :run-test name :style :none) (push name failed)) (error (e) (declare (ignore e)) (push name errored)))) (format t \"~&PERTEST total=~D failed=~D errored=~D~%\" (length tests) (length failed) (length errored)) (dolist (n (reverse failed)) (format t \"~&PERTEST-FAILED ~A~%\" (symbol-name n))) (dolist (n (reverse errored)) (format t \"~&PERTEST-ERRORED ~A~%\" (symbol-name n))) (uiop:quit 0))) (error (e) (format t \"~&VERIFY-FAILED: ~A~%\" e) (uiop:quit 1)))"
    ;;
  *) echo "unknown mode $mode"; exit 2 ;;
esac
ros run --eval "$setup" --eval "(progn (ql:quickload :rove :silent t) (format t \"~&ROVE-FROM ~A~%\" (asdf:system-source-directory :rove)))" --eval "$body" < /dev/null > "$dir.log" 2>&1
status=$?
grep -E "PERTEST|ROVE-FROM|SUITES=|VERIFY-OK|VERIFY-FAILED|FAILED=|COPY-WARNING|tests? completed|of [0-9]+ tests? failed" "$dir.log" | tail -20
echo "suites run: $(grep -c "testing '" "$dir.log")  exit: $status  log: $dir.log"
exit $status
````

### 付録 D: `/tmp/trsplit/snapshot.sh` — HEAD＋指定したパスの状態を commit オブジェクトにする（index は汚さない）

````bash
#!/usr/bin/env bash
# Print the id of a commit object holding HEAD plus the working-tree state of
# the listed paths (added, changed or deleted), for verify.sh to test before
# anything is committed.  Uses a private index file: the real index, the
# branch and every other uncommitted change stay untouched.
#   ./snapshot.sh PATH...   ->  prints a commit id
set -eu
repo=/home/wiz/.roswell/local-projects/cl-ai-project/cl-mcp
export GIT_INDEX_FILE=/tmp/trsplit/snapshot-index
rm -f "$GIT_INDEX_FILE"
git -C "$repo" read-tree HEAD
git -C "$repo" add -A -- "$@"
tree=$(git -C "$repo" write-tree)
git -C "$repo" commit-tree "$tree" -p HEAD -m "snapshot for verify.sh"
rm -f "$GIT_INDEX_FILE"
````

### 付録 E（中止した PR2 用）: `/tmp/trsplit/hooks.py` — 2 つの asdf:perform メソッドを worker 専用モジュールへ移す（Task 5）

````python
#!/usr/bin/env python3
"""Move the two global ASDF:PERFORM methods from the Rove backend to a worker-only module.

Usage: python3 -I hooks.py ROOT

ROOT is a cl-mcp checkout after the test-runner split (PR1).  The two methods
move verbatim, with the comment lines above them, from
src/test-runner/rove.lisp to the new src/worker/test-runner-hooks.lisp, which
only src/worker/main.lisp loads.  rove.lisp exports what the methods use, and
tests/test-runner-test.lisp loads the hooks for the test that relies on them.
Every textual anchor must match exactly once.
"""
import os
import re
import sys

ROOT = sys.argv[1]


def fail(message):
    sys.exit('hooks.py: ' + message)


def read(rel):
    return open(os.path.join(ROOT, rel), encoding='utf-8').read()


def write(rel, text):
    open(os.path.join(ROOT, rel), 'w', encoding='utf-8').write(text)


def replace_once(text, old, new, where):
    if text.count(old) != 1:
        fail(f'{where}: anchor matched {text.count(old)} times: {old[:60]!r}')
    return text.replace(old, new)


def cut_form(text, head):
    """Remove the top-level form starting with HEAD, with the comment lines just above it."""
    start = text.find('\n' + head)
    if start < 0 or text.count('\n' + head) != 1:
        fail(f'form {head!r} not found exactly once')
    start += 1
    depth, i = 0, start
    in_string = False
    while True:
        c = text[i]
        if in_string:
            if c == '\\':
                i += 1
            elif c == '"':
                in_string = False
        elif c == ';':
            i = text.index('\n', i)
            continue
        elif c == '"':
            in_string = True
        elif c == '#' and text[i + 1] == '\\':
            i += 2
        elif c == '(':
            depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0:
                break
        i += 1
    end = i + 1
    # Comment lines directly above the form go with it.
    begin = start
    while True:
        prev = text.rfind('\n', 0, begin - 1)
        line = text[prev + 1:begin - 1]
        if line.lstrip().startswith(';'):
            begin = prev + 1
        else:
            break
    form = text[begin:end]
    rest = text[:begin].rstrip('\n') + '\n\n' + text[end:].lstrip('\n')
    return form, rest


rove = read('src/test-runner/rove.lisp')
after, rove = cut_form(rove, '(defmethod asdf:perform :after ((operation asdf:load-op) (component asdf:cl-source-file))')
around, rove = cut_form(rove, '(defmethod asdf:perform :around ((operation asdf:load-op) (component asdf:cl-source-file))')

exported = ['%registered-rove-tests', '%rove-key-files-by-source', '*rove-test-source-files*']
package_end = rove.index('\n\n(in-package #:cl-mcp/src/test-runner/rove)')
defpackage = rove[:package_end]
if '(:export' in defpackage:
    defpackage = replace_once(
        defpackage, '  (:export ',
        '  (:export ' + ''.join('#:' + s + '\n           ' for s in exported), 'rove export')
else:
    if not defpackage.endswith(')'):
        fail('rove defpackage does not end with )')
    defpackage = (defpackage[:-1] + '\n  (:export ' +
                  '\n           '.join('#:' + s for s in exported) + '))')
rove = defpackage + rove[package_end:]
write('src/test-runner/rove.lisp', rove)

hooks = f''';;;; src/worker/test-runner-hooks.lisp
;;;;
;;;; ASDF hooks a worker runs on every Lisp file it loads, so that Rove's tables
;;;; name source files rather than FASLs and each Rove test remembers the file
;;;; that defined it.  Only the worker loads this module: the methods are global
;;;; to the image, and a parent process or an image shared with SLIME/Sly must
;;;; not run them on every file its user loads.

(defpackage #:cl-mcp/src/worker/test-runner-hooks
  (:use #:cl)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/test-runner/rove
                #:%registered-rove-tests
                #:%rove-key-files-by-source
                #:*rove-test-source-files*))

(in-package #:cl-mcp/src/worker/test-runner-hooks)

{after}

{around}
'''
if os.path.exists(os.path.join(ROOT, 'src/worker/test-runner-hooks.lisp')):
    fail('src/worker/test-runner-hooks.lisp already exists')
write('src/worker/test-runner-hooks.lisp', hooks)

main = read('src/worker/main.lisp')
main = replace_once(
    main,
    '  (:import-from #:cl-mcp/src/worker/handlers\n                #:register-all-handlers)\n',
    '  (:import-from #:cl-mcp/src/worker/handlers\n                #:register-all-handlers)\n'
    '  ;; Global ASDF methods for Rove; loaded by the worker alone.\n'
    '  (:import-from #:cl-mcp/src/worker/test-runner-hooks)\n',
    'src/worker/main.lisp')
write('src/worker/main.lisp', main)

test = read('tests/test-runner-test.lisp')
test = replace_once(
    test,
    '  (:import-from #:cl-mcp/tests/clhs-test)\n',
    '  (:import-from #:cl-mcp/tests/clhs-test)\n'
    '  ;; The worker\'s ASDF hooks, which record the file that defined each Rove\n'
    '  ;; test: run-tests-proves-the-source-of-selected-rove-tests relies on them.\n'
    '  (:import-from #:cl-mcp/src/worker/test-runner-hooks)\n',
    'tests/test-runner-test.lisp')
write('tests/test-runner-test.lisp', test)

for name, form in (('after', after), ('around', around)):
    print(f'moved :{name} method ({len(form.splitlines())} lines)')
````

### 付録 F: `/tmp/trsplit/split2.py` — 10 モジュール版の分割スクリプト（Task 7）

````python
#!/usr/bin/env python3
"""Split src/test-runner-core.lisp into src/test-runner/*.lisp.

Usage: python3 -I split.py ROOT

ROOT is a cl-mcp checkout whose src/test-runner-core.lisp is still the
3162-line original.  Every top-level form is moved verbatim, together with
the comment lines written just above it.  Only the replacements listed in
REPLACEMENTS change text, and each must match exactly once.  The script
refuses to run when the original's form starts differ from FORM_STARTS.
"""
import collections
import os
import re
import sys

ROOT = sys.argv[1]
CORE = os.path.join(ROOT, 'src/test-runner-core.lisp')
OUT = os.path.join(ROOT, 'src/test-runner')

# Line where each top-level form of the original starts (defpackage = 5,
# in-package = 50).
FORM_STARTS = [
    5, 50, 52, 58, 62, 71, 77, 96, 104, 126, 169, 175, 185, 199, 208, 235, 256,
    266, 271, 282, 292, 296, 313, 323, 331, 343, 355, 358, 369, 374, 382, 440,
    492, 591, 605, 616, 671, 694, 700, 724, 736, 772, 804, 817, 828, 862, 877,
    888, 908, 939, 952, 968, 971, 974, 991, 997, 1005, 1019, 1028, 1050, 1135,
    1162, 1200, 1236, 1258, 1291, 1346, 1354, 1369, 1378, 1403, 1438, 1485,
    1488, 1494, 1510, 1516, 1661, 1666, 1673, 1703, 1737, 1763, 1771, 1792,
    1862, 1866, 1880, 1918, 1929, 1934, 1954, 2109, 2178, 2183, 2191, 2200,
    2213, 2219, 2240, 2323, 2340, 2378, 2388, 2433, 2453, 2465, 2509, 2538,
    2560, 2565, 2571, 2576, 2592, 2611, 2621, 2625, 2652, 2670, 2683, 2700,
    2722, 2733, 2749, 2774, 2786, 2836, 2842, 2854, 2860, 2876, 2910, 2922,
    2932, 2942, 3015, 3055, 3061, 3077]

# Module -> (one-line purpose, form start lines in original order).
MODULES = collections.OrderedDict([
    ('printing', ('Printing a failure\'s values within character, depth and stack limits.',
                  [256, 266, 271, 282, 292, 296, 313, 323, 331, 343, 355, 358,
                   369, 374, 382, 440, 492, 591])),
    ('result', ('Output capture, test result and failure-detail tables, and the results for runs that never ran.',
                [52, 58, 77, 235, 605, 616, 671, 968, 971, 974, 991, 997, 1005,
                 1019, 1028, 1050, 1135, 1162])),
    ('detection', ('The test frameworks an ASDF system declares, directly or transitively.',
                   [96, 104, 126, 169, 175, 185, 199])),
    ('protocol', ('The operations RUN-TESTS and the reload ask of each test framework backend, and resolving TEST and TESTS names against a backend\'s registered tests.',
                  [877, 888, 908, 939, 2836])),
    ('reload', ('Force-reloading a test system and knowing which files and packages a reload touches.',
                [62, 71, 1291, 1346, 1354, 1369, 1378, 1485, 1488, 1494, 1510,
                 1516, 1866, 2670, 2700, 2733, 2749, 2774])),
    ('asdf-fallback', ('Running a system\'s tests through ASDF:TEST-SYSTEM when no framework backend applies.',
                       [2109])),
    ('rove-report', ('Failure details and tallies read from Rove\'s results.',
                     [694, 700, 724, 736, 772, 804, 817, 828, 1661, 1666, 1673,
                      1703, 1737])),
    ('rove', ('The Rove backend.',
              [862, 1403, 1438, 1763, 1771, 1792, 1862, 1880, 1918, 1929, 1934,
               1954, 3061])),
    ('prove', ('The prove backend.',
               [2178, 2183, 2191, 2200, 2213, 2219, 2240])),
    ('fiveam', ('The FiveAM backend.',
                [2323, 2340, 2378, 2388, 2433, 2453, 2465, 2509, 2538, 2560,
                 2565, 2571, 2576, 2592, 2611, 2621, 2625, 2652, 2683, 2722,
                 2786, 2842, 2854, 2860, 2876, 2910, 2922, 2932, 2942, 3015,
                 3055])),
])
CORE_FORMS = [208, 952, 1258, 3077]
DEADLINE_FORMS = [1200, 1236]   # appended to src/utils/deadline.lisp

# (form start, old text, new text): the only text that changes.
REPLACEMENTS = [
    (1516,
     "                (ignore-errors\n"
     "                  (%fiveam-purge-ghost-tests (cons system-name sub-systems)))\n",
     "                (dolist (framework *test-backends*)\n"
     "                  (ignore-errors\n"
     "                    (backend-forget-before-clear framework (cons system-name sub-systems))))\n"),
    (1516,
     "                (ignore-errors (%rove-purge-ghost-suites system-name))))\n",
     "                (dolist (framework *test-backends*)\n"
     "                  (ignore-errors (backend-forget-after-asd-reload framework system-name)))))\n"),
    (877,
     "  (ecase framework\n"
     "    (:rove (or (%registered-rove-tests) (make-hash-table :test 'eq)))\n"
     "    (:fiveam\n"
     "     (let ((registered (make-hash-table :test 'eq)))\n"
     "       (dolist (name (uiop:symbol-call :fiveam :test-names))\n"
     "         (when (and (symbolp name) (uiop:symbol-call :fiveam :get-test name))\n"
     "           (setf (gethash name registered) t)))\n"
     "       registered))))",
     "  (ecase framework\n"
     "    ((:rove :fiveam) (backend-registered-tests framework))))"),
    (3077,
     None,  # the CASE block, replaced by RUN_TESTS_DISPATCH below
     None),
]

RUN_TESTS_DISPATCH = """\
        (let ((library (case fw (:rove "Rove") (:fiveam "FiveAM"))))
          (cond
            ((and library (not (find-package fw)))
             (when selective-requested-p
               (error
                "Selective test execution with TEST/TESTS requires ~A for system ~A"
                library system-name))
             (log-event :warn "test.runner" "message"
                        (format nil "~A not loaded, using ASDF fallback" library))
             (run-asdf-fallback system-name))
            (selective-requested-p
             (backend-run-selected fw system-name test tests))
            (t
             (backend-run-system fw system-name)))))
"""

PROTOCOL_FORMS = """\
(defparameter *test-backends* '(:rove :fiveam :prove :asdf)
  "The framework keywords whose reload hooks %ENSURE-SYSTEM-LOADED calls, in order.")

(defgeneric backend-run-system (framework system-name)
  (:documentation "Run every test of SYSTEM-NAME with FRAMEWORK and return the result table."))

(defgeneric backend-run-selected (framework system-name test tests)
  (:documentation "Run only TEST, a name, or TESTS, a list of names, of SYSTEM-NAME with
FRAMEWORK and return the result table.  A framework without a method cannot
select tests.")
  (:method (framework system-name test tests)
    (declare (ignore framework system-name test tests))
    (error "Selective test execution is currently supported only with Rove")))

(defgeneric backend-registered-tests (framework)
  (:documentation "Return an EQ hash table whose keys are the test names FRAMEWORK can run.")
  (:method (framework)
    (declare (ignore framework))
    nil))

(defgeneric backend-forget-before-clear (framework system-names)
  (:documentation "Forget FRAMEWORK's tests made by the files a reload of SYSTEM-NAMES will
load again.  Called before ASDF:CLEAR-SYSTEM, while those systems are still
registered.")
  (:method (framework system-names)
    (declare (ignore framework system-names))
    nil))

(defgeneric backend-forget-after-asd-reload (framework system-name)
  (:documentation "Forget FRAMEWORK's tests made by the files ASDF's new plan for SYSTEM-NAME
will load.  Called after the system's .asd has been read again.")
  (:method (framework system-name)
    (declare (ignore framework system-name))
    nil))
"""

METHODS = {
    'rove': """\
(defmethod backend-run-system ((framework (eql :rove)) system-name)
  (run-rove-tests system-name))

(defmethod backend-run-selected ((framework (eql :rove)) system-name test tests)
  (run-rove-selected-tests (%select-rove-tests system-name test tests)))

(defmethod backend-registered-tests ((framework (eql :rove)))
  (or (%registered-rove-tests) (make-hash-table :test 'eq)))

(defmethod backend-forget-after-asd-reload ((framework (eql :rove)) system-name)
  (%rove-purge-ghost-suites system-name))
""",
    'fiveam': """\
(defmethod backend-run-system ((framework (eql :fiveam)) system-name)
  (run-fiveam-tests system-name))

(defmethod backend-run-selected ((framework (eql :fiveam)) system-name test tests)
  (declare (ignore system-name))
  (run-fiveam-selected-tests (%selected-test-symbols test tests framework)))

(defmethod backend-registered-tests ((framework (eql :fiveam)))
  (let ((registered (make-hash-table :test 'eq)))
    (dolist (name (uiop:symbol-call :fiveam :test-names))
      (when (and (symbolp name) (uiop:symbol-call :fiveam :get-test name))
        (setf (gethash name registered) t)))
    registered))

(defmethod backend-forget-before-clear ((framework (eql :fiveam)) system-names)
  (%fiveam-purge-ghost-tests system-names))
""",
    'prove': """\
(defmethod backend-run-system ((framework (eql :prove)) system-name)
  (run-prove-tests system-name))
""",
    'asdf-fallback': """\
(defmethod backend-run-system (framework system-name)
  (declare (ignore framework))
  (run-asdf-fallback system-name))
""",
}

# The symbols the facade keeps exporting, and where each now lives.
FACADE_EXPORTS = [
    ('run-tests', 'core'), ('detect-test-framework', 'core'),
    ('make-load-failure-result', 'result'), ('make-timeout-result', 'result'),
    ('coerce-timeout-seconds', 'utils/deadline'),
    ('call-with-test-run-deadline', 'core'),
    ('*test-debug-output*', 'result'), ('*load-lock-wrapper*', 'reload'),
    ('*max-test-output-length*', 'result')]


def fail(message):
    sys.exit('split.py: ' + message)


lines = open(CORE, encoding='utf-8').read().split('\n')
if len(lines) < 3162 or not lines[4].startswith('(defpackage #:cl-mcp/src/test-runner-core'):
    fail('src/test-runner-core.lisp is not the original; refusing to split it again')
for start in FORM_STARTS:
    if not lines[start - 1].startswith('('):
        fail(f'line {start} does not start a top-level form')


def is_comment_or_blank(line):
    return line.strip() == '' or line.lstrip().startswith(';')


# Slice the file into forms; comment lines just above a form go with it.
forms = {}
for i, start in enumerate(FORM_STARTS):
    end = FORM_STARTS[i + 1] - 1 if i + 1 < len(FORM_STARTS) else len(lines)
    body = lines[start - 1:end]
    while body and is_comment_or_blank(body[-1]):
        body.pop()
    forms[start] = body
leading = {}
for i, start in enumerate(FORM_STARTS):
    prev_end = FORM_STARTS[i - 1] - 1 + len(forms[FORM_STARTS[i - 1]]) if i else 0
    block = lines[prev_end:start - 1]
    while block and block[0].strip() == '':
        block.pop(0)
    leading[start] = block


def form_text(start):
    text = '\n'.join(leading[start] + forms[start])
    return text


texts = {s: form_text(s) for s in FORM_STARTS}

for start, old, new in REPLACEMENTS:
    if old is None:
        text = texts[start]
        begin = text.find('        (case fw\n')
        stop = text.find('    (test-resolution-error (e)')
        if begin < 0 or stop < 0 or text.count('        (case fw\n') != 1:
            fail('run-tests dispatch block not found exactly once')
        texts[start] = text[:begin] + RUN_TESTS_DISPATCH + text[stop:]
        continue
    if texts[start].count(old) != 1:
        fail(f'replacement in form {start} matched {texts[start].count(old)} times')
    texts[start] = texts[start].replace(old, new)

placed = [s for _, (_, ss) in MODULES.items() for s in ss] + CORE_FORMS + DEADLINE_FORMS
missing = sorted(set(FORM_STARTS) - set(placed) - {5, 50})
doubled = sorted(s for s, n in collections.Counter(placed).items() if n > 1)
if missing or doubled:
    fail(f'forms not placed: {missing}; placed twice: {doubled}')

# Imports of the original package, by home package.
defpackage = '\n'.join(forms[5])
external = collections.OrderedDict()
for m in re.finditer(r'\(:import-from #:(\S+)((?:\s+#:[^\s()]+)+)\)', defpackage):
    external[m.group(1)] = re.findall(r'#:([^\s()]+)', m.group(2))

module_text = collections.OrderedDict()
for name, (_, starts) in MODULES.items():
    parts = [texts[s] for s in starts]
    if name == 'protocol':
        parts = [PROTOCOL_FORMS.rstrip('\n')] + parts
    if name in METHODS:
        parts.append(METHODS[name].rstrip('\n'))
    module_text[name] = '\n\n'.join(parts)
module_text['core'] = '\n\n'.join(texts[s] for s in CORE_FORMS)

TOKEN = re.compile(r"[^\s()'`,#\"|;]+")


def code_tokens(text):
    text = re.sub(r'"(?:\\.|[^"\\])*"', '', text)
    text = re.sub(r';[^\n]*', '', text)
    return set(t.lower() for t in TOKEN.findall(text))


DEFINER = re.compile(r'^\((?:defun|defmacro|defvar|defparameter|defclass|define-condition|defgeneric)\s+([^\s()]+)', re.M)
defined_in = {}
for name, text in module_text.items():
    for sym in DEFINER.findall(text):
        defined_in.setdefault(sym.lower(), name)
for start in DEADLINE_FORMS:
    for sym in DEFINER.findall(texts[start]):
        defined_in[sym.lower()] = 'utils/deadline'

uses = {}
for name, text in module_text.items():
    tokens = code_tokens(text)
    own = {s for s, home in defined_in.items() if home == name}
    deps = collections.defaultdict(list)
    for sym, home in defined_in.items():
        if home != name and sym in tokens and sym not in own:
            deps[home].append(sym)
    uses[name] = deps

exports = collections.defaultdict(set)
for name, deps in uses.items():
    for home, syms in deps.items():
        exports[home].update(syms)
# What the facade re-exports is exported by its home package too.
for sym, home in FACADE_EXPORTS:
    if home not in ('core', 'utils/deadline'):
        exports[home].add(sym)

LAYER = {'printing': 0, 'utils/deadline': 0, 'result': 1, 'detection': 1,
         'protocol': 2, 'reload': 3, 'asdf-fallback': 3, 'rove-report': 3,
         'rove': 4, 'prove': 4, 'fiveam': 4, 'core': 5}
BACKENDS = {'rove', 'prove', 'fiveam'}
for name, deps in uses.items():
    for home in deps:
        if LAYER[home] >= LAYER[name] and not (home == 'rove-report' and name == 'rove'):
            fail(f'{name} would import {home} ({", ".join(sorted(deps[home]))})')
        if name in BACKENDS and home in BACKENDS:
            fail(f'backend {name} would import backend {home}')


def package(name):
    if name == 'core':
        return 'cl-mcp/src/test-runner-core'
    if name == 'utils/deadline':
        return 'cl-mcp/src/utils/deadline'
    return 'cl-mcp/src/test-runner/' + name


def import_clause(pkg, syms):
    syms = sorted(set(syms))
    return ('  (:import-from #:' + pkg + '\n' +
            '\n'.join('                #:' + s for s in syms) + ')')


def defpackage_for(name, purpose):
    tokens = code_tokens(module_text[name])
    clauses = ['  (:use #:cl)']
    if name == 'core':
        clauses.append('  (:documentation "Run tests with RUN-TESTS; the names other modules import from the test runner.")')
    for pkg, syms in external.items():
        used = [s for s in syms if s.lower() in tokens]
        if used:
            clauses.append(import_clause(pkg, used))
    deps = dict(uses[name])
    if name == 'core':
        for sym, home in FACADE_EXPORTS:
            if home != 'core':
                deps.setdefault(home, []).append(sym)
    for home in sorted(deps, key=lambda h: (LAYER[h], h)):
        clauses.append(import_clause(package(home), deps[home]))
    if name == 'core':
        # Loaded for their methods on the protocol: RUN-TESTS reaches every
        # backend through the generic functions only.
        clauses.append('  ;; Every backend, for its methods on the protocol.')
        for backend in ('asdf-fallback', 'fiveam', 'prove', 'rove'):
            if backend not in deps:
                clauses.append('  (:import-from #:' + package(backend) + ')')
    if name == 'core':
        out = [s for s, _ in FACADE_EXPORTS]
    else:
        out = sorted(exports[name])
    if out:
        clauses.append('  (:export ' + '\n           '.join('#:' + s for s in out) + ')')
    return '(defpackage #:' + package(name) + '\n' + '\n'.join(clauses) + ')'


os.makedirs(OUT, exist_ok=True)
for name, (purpose, _) in MODULES.items():
    path = os.path.join(OUT, name + '.lisp')
    header = f';;;; src/test-runner/{name}.lisp\n;;;;\n;;;; {purpose}\n'
    body = (header + '\n' + defpackage_for(name, purpose) + '\n\n' +
            f'(in-package #:{package(name)})\n\n' + module_text[name] + '\n')
    open(path, 'w', encoding='utf-8').write(body)

core_header = (';;;; src/test-runner-core.lisp\n;;;;\n'
               ';;;; Entry point of the test runner.  Each framework backend lives in\n'
               ';;;; src/test-runner/; this package keeps the names other modules import.\n')
open(CORE, 'w', encoding='utf-8').write(
    core_header + '\n' + defpackage_for('core', None) + '\n\n' +
    '(in-package #:cl-mcp/src/test-runner-core)\n\n' + module_text['core'] + '\n')

# coerce-timeout-seconds and %parse-plain-decimal join src/utils/deadline.lisp.
deadline_path = os.path.join(ROOT, 'src/utils/deadline.lisp')
deadline = open(deadline_path, encoding='utf-8').read()
anchor = '  (:export #:call-with-deadline-thread\n'
if deadline.count(anchor) != 1:
    fail('utils/deadline export anchor not found exactly once')
deadline = deadline.replace(anchor, anchor + '           #:coerce-timeout-seconds\n')
deadline = deadline.rstrip('\n') + '\n\n' + '\n\n'.join(texts[s] for s in DEADLINE_FORMS) + '\n'
open(deadline_path, 'w', encoding='utf-8').write(deadline)

# Importers of coerce-timeout-seconds take it from its new home.
edits = [
    ('src/proxy.lisp',
     '  (:import-from #:cl-mcp/src/test-runner-core\n                #:coerce-timeout-seconds)\n',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:coerce-timeout-seconds)\n'),
    ('src/worker/handlers.lisp',
     '                #:call-with-test-run-deadline\n                #:coerce-timeout-seconds\n                #:make-timeout-result\n                #:*load-lock-wrapper*)\n',
     '                #:call-with-test-run-deadline\n                #:make-timeout-result\n                #:*load-lock-wrapper*)\n'),
    ('src/worker/handlers.lisp',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:call-with-deadline-thread)\n',
     '  (:import-from #:cl-mcp/src/utils/deadline\n                #:call-with-deadline-thread\n                #:coerce-timeout-seconds)\n'),
]
for rel, old, new in edits:
    path = os.path.join(ROOT, rel)
    text = open(path, encoding='utf-8').read()
    if text.count(old) != 1:
        fail(f'{rel}: import clause not found exactly once')
    open(path, 'w', encoding='utf-8').write(text.replace(old, new))

# Tests that reach internals with :: name their new home package.
QUALIFIED = re.compile(r'cl-mcp/src/test-runner-core::([^\s()\'`,"]+)')
tests_dir = os.path.join(ROOT, 'tests')
for dirpath, _, files in os.walk(tests_dir):
    for file in files:
        if not file.endswith('.lisp'):
            continue
        path = os.path.join(dirpath, file)
        text = open(path, encoding='utf-8').read()

        def home_of(match):
            sym = match.group(1)
            home = defined_in.get(sym.lower())
            if home is None:
                fail(f'{path}: {sym} has no home module')
            return package(home) + '::' + sym

        new_text = QUALIFIED.sub(home_of, text)
        if new_text != text:
            open(path, 'w', encoding='utf-8').write(new_text)
            print('rewrote', os.path.relpath(path, ROOT))

for name in list(MODULES) + ['core']:
    print(f'{name:14} {len(module_text[name].splitlines()):5} lines  imports '
          + ', '.join(sorted(uses[name])))
````

## 計画作成時の基準値（HEAD `79c010f`、2026-12-08）

いずれも `verify.sh` で取った値。実行時には Task 0 で取り直し、取り直した値と比べる。

| 対象 | コマンド | 結果 |
|---|---|---|
| 分割前 | `verify.sh 79c010f compile` 相当 | 読み込み成功。style-warning 7 件（`SUCCESSP` 2、`RESULTS` 1、`ARGS` 2、`ECHO-STREAM` 1、`WORKER-ID` 1）、WARNING 0 件 |
| 分割後（試走） | `split.py` の出力を同じ手順で | 読み込み成功。style-warning は上と同じ 7 件、WARNING 0 件、undefined function / variable 0 件 |
| 分割前 | `verify.sh 79c010f suite test-runner-test` | `VERIFY-FAILED: The value -4 is not of type (UNSIGNED-BYTE 44)`。`run-tests-contains-required-fields` の開始時に Rove のレポーター（`ROVE/MISC/STREAM::INDENT-STREAM`）の中で発生 |
| 分割後（試走） | 同上 | 同じエラー、同じ場所 |
| 分割前 | `verify.sh 79c010f quick-except test-runner-test` | `SUITES=81`、`FAILED=NIL` |
| 分割後（試走） | `verify.sh <試走ディレクトリ> quick-except test-runner-test` | `SUITES=81`、`FAILED=NIL` |
| 分割前 | 本来の作業ツリーで `rove tests/test-runner-test.lisp` | 同じエラー（コピーと隔離手順が原因ではないことの確認） |
| CI | `79c010f` の Test ジョブ（full tier） | success |
