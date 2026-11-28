#!/usr/bin/env python3
"""Checks that the README's counter example is exactly modules/examples/shared/src/main/scala/stui/examples/Counter.scala from its
`package` line on (M3e review cycle 3), so the README never shows a program that differs from the one CI compiles and tests. The
README block compared is the first ```scala block that starts with `package stui.examples`, so other Scala blocks may come before it.

Usage: python3 scripts/check-readme-counter.py   (from the repository root; exits 0 when equal, 1 with a diff otherwise)
"""

import difflib
import re
import sys

COUNTER = "modules/examples/shared/src/main/scala/stui/examples/Counter.scala"


def main():
    source = open(COUNTER, encoding="utf-8").read()
    expected = source[source.index("package stui.examples"):].rstrip() + "\n"
    readme = open("README.md", encoding="utf-8").read()
    match = re.search(r"```scala\n(package stui\.examples\n.*?)```", readme, re.S)
    if match is None:
        print("README.md has no ```scala block that starts with `package stui.examples`")
        return 1
    actual = match.group(1)
    if actual == expected:
        print("OK: the README counter equals Counter.scala")
        return 0
    print("the README counter differs from Counter.scala:")
    sys.stdout.writelines(difflib.unified_diff(actual.splitlines(True), expected.splitlines(True), "README.md", COUNTER))
    return 1


if __name__ == "__main__":
    sys.exit(main())
