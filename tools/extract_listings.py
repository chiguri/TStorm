#!/usr/bin/env python3
"""Extract lstlisting bodies, preserving TeX line numbers for syntax checks."""
import argparse
from pathlib import Path
import re
import sys


def extract(source: str, seconds_to_ms: bool = False, *, skip_first_listing: bool = False) -> str:
    inside = False
    count = 0
    result = []
    for line in source.splitlines(keepends=True):
        if re.match(r"^\s*\\begin\{lstlisting\}(?:\[.*\])?\s*$", line):
            if inside:
                raise ValueError("nested lstlisting")
            inside = True
            count += 1
            result.append("\n")
        elif re.match(r"^\s*\\end\{lstlisting\}\s*$", line):
            if not inside:
                raise ValueError("unmatched end of lstlisting")
            inside = False
            result.append("\n")
        elif inside and (not skip_first_listing or count > 1):
            if seconds_to_ms:
                line = re.sub(
                    r"\b([0-9]+)\s*s\b",
                    lambda m: str(int(m[1]) * 1000) + "ms",
                    line,
                )
            result.append(line)
        else:
            result.append("\n")
    if inside:
        raise ValueError("unterminated lstlisting")
    if count <= int(skip_first_listing):
        raise ValueError("no lstlisting found after skipping the first" if skip_first_listing
                         else "no lstlisting found")
    return "".join(result)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("paper", type=Path)
    parser.add_argument("--seconds-to-ms", action="store_true",
                        help="explicitly convert the paper's integer seconds to ms")
    parser.add_argument("--skip-first-listing", action="store_true",
                        help="skip the opening TEFRP example while preserving line numbers")
    args = parser.parse_args()
    try:
        sys.stdout.write(extract(args.paper.read_text(encoding="utf-8"), args.seconds_to_ms,
                                 skip_first_listing=args.skip_first_listing))
    except (OSError, UnicodeError, ValueError) as error:
        print(error, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
