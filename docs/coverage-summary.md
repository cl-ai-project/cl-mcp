# カバレッジサマリ

`scripts/coverage.ros` が生成する。手で編集しないこと。

- 計測コミット: 170cafc
- SBCL: 2.5.0.roswell
- ASDF: 3.3.7.4
- Rove: cacea73
- テスト階層: full (109 スイート、追加の Coalton テストなし)
- 任意システム (計測終了時の親プロセス): coalton/library 未ロード、cl-spec ロード済み、fiveam ロード済み
- リセット時点: 計装、スイートのロード、検算の完了後、Rove 実行の直前
- 計測ファイル数: 114
- 式カバレッジ合計: 69336/74972 (92.5%)
- 分岐カバレッジ合計: 7825/9190 (85.1%)

親プロセスだけを計測している。ワーカー子プロセスの実行は含まない。テスト中の再ロードは計上される場合がある。数値の解釈は`scripts/coverage-scope.md` を参照。

| ファイル | 式 | 式% | 分岐 | 分岐% |
|---|---|---|---|---|
| src/worker/main.lisp | 52/272 | 19.1 | 2/16 | 12.5 |
| src/log.lisp | 85/174 | 48.9 | 4/16 | 25.0 |
| src/run.lisp | 116/190 | 61.1 | 12/18 | 66.7 |
| src/project-root.lisp | 101/151 | 66.9 | 6/10 | 60.0 |
| src/clos.lisp | 33/49 | 67.3 | 5/6 | 83.3 |
| src/yason-compat.lisp | 12/17 | 70.6 | 1/2 | 50.0 |
| src/wire/framing.lisp | 50/69 | 72.5 | 11/12 | 91.7 |
| src/test-runner/rove-report.lisp | 359/483 | 74.3 | 26/36 | 72.2 |
| src/worker/handlers.lisp | 527/697 | 75.6 | 20/40 | 50.0 |
| src/tcp.lisp | 425/547 | 77.7 | 18/36 | 50.0 |
| src/spec-execution.lisp | 165/211 | 78.2 | 23/32 | 71.9 |
| src/project-scaffold-core.lisp | 333/418 | 79.7 | 22/32 | 68.8 |
| src/lisp-read-file.lisp | 1447/1787 | 81.0 | 183/264 | 69.3 |
| src/test-runner/protocol.lisp | 203/244 | 83.2 | 18/24 | 75.0 |
| src/test-runner/asdf-fallback.lisp | 91/109 | 83.5 | 5/8 | 62.5 |
| src/test-runner/rove.lisp | 1001/1198 | 83.6 | 88/114 | 77.2 |
| src/lisp-patch-form.lisp | 1224/1437 | 85.2 | 127/174 | 73.0 |
| src/clhs.lisp | 419/490 | 85.5 | 42/60 | 70.0 |
| src/extension-api.lisp | 50/58 | 86.2 | 5/10 | 50.0 |
| src/repl.lisp | 125/145 | 86.2 | 11/18 | 61.1 |
| src/repl-core.lisp | 490/566 | 86.6 | 22/28 | 78.6 |
| src/validate.lisp | 728/830 | 87.7 | 88/102 | 86.3 |
| src/http.lisp | 1148/1301 | 88.2 | 165/196 | 84.2 |
| src/worker/server.lisp | 410/463 | 88.6 | 35/46 | 76.1 |
| src/test-runner-core.lisp | 150/169 | 88.8 | 25/30 | 83.3 |
| src/test-runner/detection.lisp | 111/125 | 88.8 | 15/24 | 62.5 |
| src/tools/spec-entry.lisp | 525/589 | 89.1 | 35/40 | 87.5 |
| src/clos-verify-core.lisp | 932/1045 | 89.2 | 123/154 | 79.9 |
| src/protocol.lisp | 859/957 | 89.8 | 145/174 | 83.3 |
| src/system-loader-core.lisp | 457/507 | 90.1 | 34/38 | 89.5 |
| src/spec-adapter-core.lisp | 721/798 | 90.4 | 56/70 | 80.0 |
| src/system-loader.lisp | 67/74 | 90.5 | 6/8 | 75.0 |
| src/tools/define-tool.lisp | 205/226 | 90.7 | 7/12 | 58.3 |
| src/tools/spec-input.lisp | 617/679 | 90.9 | 67/88 | 76.1 |
| src/test-runner/printing.lisp | 429/472 | 90.9 | 58/74 | 78.4 |
| src/worker/init-hook.lisp | 243/267 | 91.0 | 11/18 | 61.1 |
| src/tools/spec-batch.lisp | 791/868 | 91.1 | 71/82 | 86.6 |
| src/project-scaffold.lisp | 566/620 | 91.3 | 27/40 | 67.5 |
| src/tools/registry.lisp | 271/296 | 91.6 | 37/42 | 88.1 |
| src/request-lifecycle.lisp | 109/119 | 91.6 | 8/8 | 100.0 |
| src/code-core.lisp | 1846/2012 | 91.7 | 251/306 | 82.0 |
| src/fs.lisp | 915/992 | 92.2 | 84/104 | 80.8 |
| src/utils/project-files.lisp | 107/116 | 92.2 | 23/26 | 88.5 |
| src/tools/pool-kill-worker.lisp | 143/155 | 92.3 | 8/8 | 100.0 |
| src/pool.lisp | 2263/2452 | 92.3 | 291/324 | 89.8 |
| src/worker-client.lisp | 1780/1920 | 92.7 | 215/250 | 86.0 |
| src/source-reader.lisp | 272/293 | 92.8 | 45/52 | 86.5 |
| src/lisp-edit-form.lisp | 2933/3155 | 93.0 | 347/404 | 85.9 |
| src/source-snapshot.lisp | 121/130 | 93.1 | 5/6 | 83.3 |
| src/tools/pool-status.lisp | 69/74 | 93.2 | 10/12 | 83.3 |
| src/macroexpand-request.lisp | 459/492 | 93.3 | 53/62 | 85.5 |
| src/cst.lisp | 1117/1195 | 93.5 | 145/174 | 83.3 |
| src/utils/clgrep.lisp | 971/1038 | 93.5 | 107/122 | 87.7 |
| src/inline-cancel.lisp | 73/78 | 93.6 | 8/8 | 100.0 |
| src/worker/fasl-cache.lisp | 399/426 | 93.7 | 35/42 | 83.3 |
| src/test-runner/result.lisp | 534/570 | 93.7 | 59/66 | 89.4 |
| src/test-runner/fiveam.lisp | 1128/1204 | 93.7 | 131/154 | 85.1 |
| src/inspect-core.lisp | 1019/1087 | 93.7 | 93/112 | 83.0 |
| src/clos-core.lisp | 1178/1255 | 93.9 | 125/154 | 81.2 |
| src/fs-read.lisp | 234/249 | 94.0 | 22/30 | 73.3 |
| src/clgrep.lisp | 346/368 | 94.0 | 30/36 | 83.3 |
| src/lisp-macroexpand.lisp | 153/162 | 94.4 | 2/2 | 100.0 |
| src/parinfer.lisp | 425/448 | 94.9 | 136/148 | 91.9 |
| src/tools/clos-response-builders.lisp | 1084/1142 | 94.9 | 91/100 | 91.0 |
| src/test-runner/prove.lisp | 430/453 | 94.9 | 27/36 | 75.0 |
| src/reset-events.lisp | 169/178 | 94.9 | 16/18 | 88.9 |
| src/spec-adapter-report.lisp | 4045/4254 | 95.1 | 359/388 | 92.5 |
| src/tools/repl-session.lisp | 274/288 | 95.1 | 52/58 | 89.7 |
| src/test-runner/reload.lisp | 632/661 | 95.6 | 77/94 | 81.9 |
| src/tools/spec-setup.lisp | 223/233 | 95.7 | 14/18 | 77.8 |
| src/package-context.lisp | 1050/1097 | 95.7 | 105/128 | 82.0 |
| src/utils/paths.lisp | 597/621 | 96.1 | 51/54 | 94.4 |
| src/utils/sanitize.lisp | 854/888 | 96.2 | 167/184 | 90.8 |
| src/frame-inspector.lisp | 755/785 | 96.2 | 69/78 | 88.5 |
| src/debugger-preview.lisp | 434/451 | 96.2 | 42/48 | 87.5 |
| src/proxy.lisp | 649/674 | 96.3 | 60/66 | 90.9 |
| src/lisp-edit-form-core.lisp | 2745/2850 | 96.3 | 430/476 | 90.3 |
| src/tools/spec-response-builders.lisp | 4257/4417 | 96.4 | 260/286 | 90.9 |
| src/macroexpand-core.lisp | 423/438 | 96.6 | 36/40 | 90.0 |
| src/utils/printing.lisp | 114/118 | 96.6 | 25/26 | 96.2 |
| src/utils/deadline.lisp | 408/422 | 96.7 | 60/70 | 85.7 |
| src/code-refs-core.lisp | 1838/1898 | 96.8 | 244/272 | 89.7 |
| src/code-refs-scan.lisp | 1886/1947 | 96.9 | 270/324 | 83.3 |
| src/project-scaffold-ownership.lisp | 309/318 | 97.2 | 37/42 | 88.1 |
| src/utils/file-discovery.lisp | 697/717 | 97.2 | 131/146 | 89.7 |
| src/tools/response-builders.lisp | 3325/3419 | 97.3 | 368/398 | 92.5 |
| src/tools/helpers.lisp | 324/332 | 97.6 | 44/46 | 95.7 |
| src/utils/fasls.lisp | 471/482 | 97.7 | 64/70 | 91.4 |
| src/paren-diagnostics.lisp | 2007/2053 | 97.8 | 261/280 | 93.2 |
| src/utils/bounded-stream.lisp | 234/239 | 97.9 | 28/30 | 93.3 |
| src/warning-records.lisp | 368/375 | 98.1 | 41/48 | 85.4 |
| src/utils/lenient-read.lisp | 369/376 | 98.1 | 42/58 | 72.4 |
| src/test-runner.lisp | 117/119 | 98.3 | 10/14 | 71.4 |
| src/spec-core-record.lisp | 1153/1171 | 98.5 | 199/218 | 91.3 |
| src/source-lexer.lisp | 284/286 | 99.3 | 73/74 | 98.6 |
| src/object-registry.lisp | 302/304 | 99.3 | 28/28 | 100.0 |
| src/code.lisp | 209/210 | 99.5 | 11/14 | 78.6 |
| src/tools/spec-tools.lisp | 127/127 | 100.0 | 0/0 | N/A |
| src/tools/spec-setup-validation.lisp | 29/29 | 100.0 | 6/6 | 100.0 |
| src/project-scaffold-templates.lisp | 18/18 | 100.0 | 0/0 | N/A |
| src/server-instructions.lisp | 31/31 | 100.0 | 2/2 | 100.0 |
| src/tools/all.lisp | 2/2 | 100.0 | 0/0 | N/A |
| src/utils/compilation-unit.lisp | 28/28 | 100.0 | 4/4 | 100.0 |
| src/inspect.lisp | 24/24 | 100.0 | 0/0 | N/A |
| src/utils/strings.lisp | 21/21 | 100.0 | 4/4 | 100.0 |
| src/utils/request-debugger-boundary.lisp | 193/193 | 100.0 | 3/8 | 37.5 |
| src/source-document.lisp | 202/202 | 100.0 | 22/26 | 84.6 |
| src/utils/nesting.lisp | 359/359 | 100.0 | 96/98 | 98.0 |
| src/utils/request-debugger-boundary-protocol.lisp | 34/34 | 100.0 | 0/0 | N/A |
| src/utils/hash.lisp | 27/27 | 100.0 | 2/2 | 100.0 |
| src/utils/system.lisp | 8/8 | 100.0 | 0/0 | N/A |
| src/state.lisp | 39/39 | 100.0 | 5/6 | 83.3 |
| src/utils/random.lisp | 20/20 | 100.0 | 0/0 | N/A |
| src/core.lisp | 6/6 | 100.0 | 0/0 | N/A |

## 実行済み式カウントが 0 のファイル

ロードと検算の後にカウンタをリセットする。初回のロード時だけに実行された定義や、子プロセスだけで通った式はここに現れない。

なし。
