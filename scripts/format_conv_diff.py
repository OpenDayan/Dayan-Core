#!/usr/bin/env python3
import argparse
import math
import re
import sys
from collections import defaultdict


DIFF_RE = re.compile(
    r"Diff @(?P<ho>\d+),(?P<wo>\d+),(?P<co>\d+): ref=(?P<ref>\S+) dut=(?P<dut>\S+)"
)
MODE_RE = re.compile(r"Test Mode:\s+(?P<mode>\S+)")


def parse_float(text: str) -> float:
    return float(text)


def almost_equal(a: float, b: float, atol: float) -> bool:
    return math.isclose(a, b, abs_tol=atol, rel_tol=0.0)


def fmt(value: float) -> str:
    if math.isfinite(value) and abs(value - round(value)) < 1e-6:
        return str(int(round(value)))
    return f"{value:.6g}"


def read_entries(path: str):
    mode = None
    entries = []
    with open(path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            mode_match = MODE_RE.search(line)
            if mode_match:
                mode = mode_match.group("mode")
            diff_match = DIFF_RE.search(line)
            if not diff_match:
                continue
            entries.append(
                (
                    int(diff_match.group("ho")),
                    int(diff_match.group("wo")),
                    int(diff_match.group("co")),
                    parse_float(diff_match.group("ref")),
                    parse_float(diff_match.group("dut")),
                )
            )
    return mode, entries


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Format conv host output into grouped ref/dut comparison rows."
    )
    parser.add_argument("logfile", help="Raw test stdout/stderr log file")
    parser.add_argument(
        "--only-diff-rows",
        action="store_true",
        help="Only print ho/wo rows that contain at least one mismatch",
    )
    parser.add_argument(
        "--atol",
        type=float,
        default=0.0,
        help="Absolute tolerance used to mark match/mismatch",
    )
    args = parser.parse_args()

    mode, entries = read_entries(args.logfile)
    if not entries:
        print("No Diff lines found.", file=sys.stderr)
        return 1

    rows = defaultdict(list)
    matches = 0
    for ho, wo, co, ref, dut in entries:
        ok = almost_equal(ref, dut, args.atol)
        matches += int(ok)
        rows[(ho, wo)].append((co, ref, dut, ok))

    total = len(entries)
    mismatches = total - matches

    print(f"mode: {mode or 'unknown'}")
    print(f"entries: {total}, matches: {matches}, mismatches: {mismatches}, atol: {args.atol}")

    for (ho, wo) in sorted(rows):
        cols = sorted(rows[(ho, wo)], key=lambda item: item[0])
        if args.only_diff_rows and all(ok for _, _, _, ok in cols):
            continue
        ref_line = ", ".join(fmt(ref) for _, ref, _, _ in cols)
        dut_line = ", ".join(fmt(dut) for _, _, dut, _ in cols)
        delta_line = ", ".join(fmt(dut - ref) for _, ref, dut, _ in cols)
        mark_line = " ".join("=" if ok else "!" for _, _, _, ok in cols)
        co_line = ", ".join(str(co) for co, _, _, _ in cols)
        print()
        print(f"[ho={ho} wo={wo}]")
        print(f"co:    [{co_line}]")
        print(f"ref:   [{ref_line}]")
        print(f"dut:   [{dut_line}]")
        print(f"delta: [{delta_line}]")
        print(f"mark:  [{mark_line}]")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
