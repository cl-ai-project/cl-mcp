"""Static counts over a cl-mcp source tree, for the rows of RFC #486's table.

Usage: python3 -I static.py SOURCE_DIR

Plain text counts, not a parse: a form split over lines or a name inside a
string or comment counts as the text says. The RFC's own figures were taken
another way, so they are not comparable with this script's. Compare a revision only with
another counted by this same script.
"""
import os
import re
import sys


def lisp_files(root, sub):
    for dirpath, _, names in os.walk(os.path.join(root, sub)):
        for name in sorted(names):
            if name.endswith(".lisp"):
                yield os.path.join(dirpath, name)


def read(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read()


def main():
    root = sys.argv[1]
    for sub in ("src", "ext", "tests", "specs"):  # specs/ only; the root specs.lisp is not in it
        files = list(lisp_files(root, sub))
        texts = [read(p) for p in files]
        loc = sum(t.count("\n") for t in texts)
        line = f"STATIC {sub} files={len(files)} loc={loc}"
        if sub in ("src", "ext"):
            joined = "\n".join(texts)
            counts = {
                "defun": len(re.findall(r"^\(defun ", joined, re.M)),
                "defvar_defparameter": len(re.findall(r"^\s*\((?:defvar|defparameter) ", joined, re.M)),
                "ignore_errors": joined.count("(ignore-errors"),
                "defclass": len(re.findall(r"^\(defclass ", joined, re.M)),
                "defgeneric": len(re.findall(r"^\(defgeneric ", joined, re.M)),
                "restart_case": joined.count("(restart-case"),
                "sb_refs": len(re.findall(r"\bsb-[a-z]+:", joined)),
                "feature_sbcl": joined.count("#+sbcl"),
            }
            line += " " + " ".join(f"{k}={v}" for k, v in counts.items())
        print(line)
    adapter = sorted(p for p in lisp_files(root, "src")
                     if os.path.basename(p).startswith("spec-"))
    print("STATIC spec_adapter files=%d loc=%d" % (
        len(adapter), sum(read(p).count("\n") for p in adapter)))
    builders = sorted(p for p in lisp_files(root, "src") if "response-builders" in p)
    print("STATIC response_builders loc=%d files=%s" % (
        sum(read(p).count("\n") for p in builders),
        ",".join(os.path.relpath(p, root) for p in builders)))
    # Files that contain both #\| and #\# anywhere: a proxy for a hand-written
    # scan of block comments that a shared lexer would replace.
    scanners = []
    for p in list(lisp_files(root, "src")) + list(lisp_files(root, "ext")):
        text = read(p)
        n = text.count("#\\|")
        if n and "#\\#" in text:
            scanners.append(f"{os.path.relpath(p, root)}:{n}")
    print(f"STATIC block_comment_scanners src+ext files={len(scanners)} {' '.join(scanners)}")


if __name__ == "__main__":
    main()
