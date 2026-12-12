"""Run the source tools on inputs where their readers are known to disagree.

Usage: python3 -I source-matrix.py OUT_DIR

Writes small fixture files to OUT_DIR/proj, then sends lisp-read-file,
lisp-check-parens, clgrep-search and a dry-run lisp-edit-form to one inline
stdio server, and prints one line per call with the first line of its text.
The reader's own view of each fixture (the "truth" a unified source layer
should agree with) is printed first, from a plain SBCL READ.
CL_SOURCE_REGISTRY and XDG_CACHE_HOME come from the caller's environment.
"""
import json
import os
import subprocess
import sys

FIXTURES = {
    # #420: a definition inside a true feature expression's PROGN.
    "feature.lisp": "(in-package #:cl-user)\n\n#+sbcl\n(progn\n  (defun inner-active () 1))\n\n"
                    "#-sbcl\n(defun inner-inactive () 2)\n\n(defun after-feature () 3)\n",
    # [ and ] are constituents: FOO[1] is one symbol.
    "bracket.lisp": "(in-package #:cl-user)\n\n(defun foo[1] () 1)\n\n(defun after-bracket () 2)\n",
    # #| inside a token does not open a comment: FOO#|bar| is one symbol.
    "hashbar.lisp": "(in-package #:cl-user)\n\n(defun hash-in-symbol () 'foo#|bar|)\n\n"
                    "(defun after-hashbar () 2)\n",
    # #394: CRLF line endings.
    "crlf.lisp": "(in-package #:cl-user)\r\n\r\n(defun crlf-one () 1)\r\n\r\n"
                 "(defun crlf-two ()\r\n  2)\r\n",
    # A genuinely broken file, for contrast.
    "unbalanced.lisp": "(in-package #:cl-user)\n\n(defun before-unbalanced () 1)\n\n"
                       "(defun unbalanced () (list 1 2)\n\n(defun after-unbalanced () 3)\n",
}

TARGETS = [  # (file, defun name)
    ("feature.lisp", "inner-active"), ("feature.lisp", "after-feature"),
    ("bracket.lisp", "foo[1]"), ("bracket.lisp", "after-bracket"),
    ("hashbar.lisp", "after-hashbar"), ("crlf.lisp", "crlf-two"),
    ("unbalanced.lisp", "after-unbalanced"),
]


def call(i, name, arguments):
    return {"jsonrpc": "2.0", "id": i, "method": "tools/call",
            "params": {"name": name, "arguments": arguments}}


def main():
    out_dir = os.path.abspath(sys.argv[1])
    proj = os.path.join(out_dir, "proj")
    os.makedirs(proj, exist_ok=True)
    for name, text in FIXTURES.items():
        with open(os.path.join(proj, name), "w", newline="") as f:
            f.write(text)

    truth = subprocess.run(
        # A file the reader refuses (unbalanced.lisp) prints the forms read
        # before it and the error; any other failure exits non-zero.
        ["ros", "run", "-e", "(sb-ext:disable-debugger)", "-e", "(setf *print-pretty* nil)", "-e",
         "(dolist (f (directory \"*.lisp\")) (with-open-file (s f) (let (forms) "
         "(handler-case (loop for x = (read s nil :eof) until (eq x :eof) "
         "do (push (if (consp x) (list (car x) (if (consp (cdr x)) (cadr x))) x) forms)) "
         "(error (e) (push (list :read-error (type-of e)) forms))) "
         "(format t \"~&TRUTH ~A:~{ ~S~}~%\" (file-namestring f) (reverse forms)))))",
         "-e", "(uiop:quit)"],
        cwd=proj, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        check=True).stdout.decode()
    print("".join(l + "\n" for l in truth.splitlines() if l.startswith("TRUTH")), end="")

    requests = [
        {"jsonrpc": "2.0", "id": 0, "method": "initialize",
         "params": {"protocolVersion": "2025-11-25", "capabilities": {},
                    "clientInfo": {"name": "v4-baseline", "version": "0"}}},
        {"jsonrpc": "2.0", "method": "notifications/initialized"},
        call(1, "fs-set-project-root", {"path": proj + "/"}),
    ]
    i = 100
    for name in FIXTURES:
        requests.append(call(i, "lisp-read-file", {"path": name, "collapsed": True})); i += 1
        requests.append(call(i, "lisp-check-parens", {"path": name})); i += 1
    for name, target in TARGETS:
        pattern = target.replace("[", "\\[").replace("]", "\\]")
        requests.append(call(i, "clgrep-search",
                             {"pattern": pattern, "path": name, "form_types": ["defun"]})); i += 1
        requests.append(call(i, "lisp-edit-form",
                             {"file_path": name, "form_type": "defun", "form_name": target,
                              "operation": "replace", "dry_run": True,
                              "content": f"(defun {target} () :edited)"})); i += 1
    by_id = {r["id"]: r for r in requests if "id" in r}

    raw = subprocess.run(
        ["ros", "run", "-e", "(sb-ext:disable-debugger)", "-e", "(setf *print-pretty* nil)", "-e", '(asdf:load-system "cl-mcp")',
         "-e", "(cl-mcp:run :transport :stdio :worker-pool nil)", "-e", "(uiop:quit)"],
        input=("\n".join(json.dumps(r) for r in requests) + "\n").encode(),
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, check=True).stdout
    with open(os.path.join(out_dir, "source-matrix-replies.jsonl"), "wb") as f:
        f.write(raw)

    replies = {}
    for line in raw.split(b"\n"):
        if line.startswith(b"{"):
            reply = json.loads(line)
            if isinstance(reply.get("id"), int):
                replies[reply["id"]] = reply

    # A tool's own refusal (isError) is part of the matrix; anything else that
    # keeps a cell from holding the tool's answer fails the run: a missing reply,
    # a JSON-RPC error (an unknown tool, say), an empty text, or a project root
    # that was not set.  The controls -- every call on crlf.lisp, and the
    # definitions after each fixture's tricky one -- must succeed, so a call the
    # tools refuse for its arguments (a parameter renamed, say) fails the run
    # instead of reading as a disagreement.
    controls = {"after-feature", "after-bracket", "crlf-two"}
    problems = []
    for rid, request in sorted(by_id.items()):
        reply = replies.get(rid)
        result = (reply or {}).get("result")
        content = (result or {}).get("content") if isinstance(result, dict) else None
        text = (content or [{}])[0].get("text", "") if content else ""
        if reply is None:
            problems.append(f"{rid}: no reply")
        elif "error" in reply:
            problems.append(f"{rid}: JSON-RPC error {reply['error'].get('message')}")
        elif rid > 0 and not text.strip():
            problems.append(f"{rid}: empty text")
        elif rid == 1 and result.get("isError"):
            problems.append(f"1: project root not set: {text[:120]}")
        elif rid >= 100 and result.get("isError"):
            args = request["params"]["arguments"]
            if (args.get("path") or args.get("file_path")) == "crlf.lisp" or \
                    args.get("form_name") in controls or args.get("pattern") in controls:
                problems.append(f"{rid}: control call refused: {text[:120]}")
    for problem in problems:
        print(f"SOURCE_ERROR {problem}")

    for rid in sorted(r for r in by_id if r >= 100 and r in replies):
        reply = replies[rid]
        params = by_id[rid]["params"]
        args = params["arguments"]
        result = reply.get("result") or {}
        text = (result.get("content") or [{}])[0].get("text", "")
        lines = [l for l in text.splitlines() if l.strip()]
        summary = " / ".join(lines[:3])[:240]
        extra = ""
        if params["name"] == "lisp-edit-form" and isinstance(result.get("preview"), str):
            extra = " preview=" + ("CRLF" if "\r\n" in result["preview"] else "LF")
        print(f"SOURCE {params['name']} {args.get('path') or args.get('file_path')} "
              f"{args.get('form_name') or args.get('pattern') or '-'} "
              f"error={bool(result.get('isError'))}{extra} :: {summary}")
    if problems:
        sys.exit(1)


if __name__ == "__main__":
    main()
