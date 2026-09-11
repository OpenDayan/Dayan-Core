#!/usr/bin/env python3
"""Offline cmodel audit using only the instruction/input/truth exported by Scala.

No arithmetic oracle is implemented here. The ChiselSim test neither imports
this script nor uses any cmodel output to decide whether RTL is correct.
"""

import argparse
import concurrent.futures
import csv
import hashlib
import json
import math
from pathlib import Path
import struct
import subprocess
from collections import Counter


def compare(vector_dir, actual):
    encoded = (vector_dir / "input.bin").read_bytes()
    size, _ = struct.unpack_from("<QQ", encoded)
    initial = encoded[16:16 + size]
    if len(actual) != size:
        raise ValueError(f"output length {len(actual)} != {size}")
    expected = bytearray(initial)
    approximate = []
    for line in (vector_dir / "expected.tsv").read_text().splitlines():
        address, width, raw, tolerance = line.split("\t")
        address, width, raw, tolerance = int(address), int(width), int(raw, 16), float(tolerance)
        expected[address:address + width] = raw.to_bytes(width, "little")
        if tolerance:
            approximate.append((address, width, tolerance))
    errors = []
    checked = bytearray(actual)
    for address, width, tolerance in approximate:
        if width != 4:
            raise ValueError("only FP32 approximate comparisons are supported")
        got = struct.unpack_from("<f", actual, address)[0]
        want = struct.unpack_from("<f", expected, address)[0]
        if not math.isfinite(got) or abs(got - want) > tolerance * max(1, abs(want)):
            errors.append(f"0x{address:x}: got={got}, expected={want}, tolerance={tolerance}")
        checked[address:address + width] = expected[address:address + width]
    for address, (got, want) in enumerate(zip(checked, expected)):
        if got != want:
            errors.append(f"0x{address:x}: byte=0x{got:02x}, expected=0x{want:02x}")
            if len(errors) >= 8:
                break
    return errors


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--vectors", type=Path, default=Path("build/neovec-functional/supported"))
    parser.add_argument("--cmodel", type=Path, default=Path.home() / "rvtng-cmodel")
    parser.add_argument("--jobs", type=int, default=8)
    parser.add_argument("--strict", action="store_true", help="fail on implemented cmodel mismatches")
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    root = args.cmodel.expanduser().resolve()
    artifacts = args.vectors.resolve()
    with (artifacts / "results.csv").open() as handle:
        rtl_rows = list(csv.DictReader(handle))
    if not rtl_rows:
        parser.error("empty Scala results manifest")
    output = artifacts / "cmodel-offline"
    output.mkdir(parents=True, exist_ok=True)
    runner = output / "macro_cmodel_runner"
    source = Path(__file__).resolve().parents[1] / "src/test/resources/neovec/macro_cmodel_runner.cpp"
    command = ["g++", "-std=c++20", "-O2", "-fwrapv", "-pthread", "-DNDEBUG",
               "-I" + str(root / "include"), str(source), str(root / "rvt64/rvt64.cpp"),
               str(root / "utils/interrupt.cpp"), "-o", str(runner)]
    with (output / "compile.log").open("w") as log:
        subprocess.run(command, stdout=log, stderr=subprocess.STDOUT, timeout=60, check=True)
    # Capture dirty checkout contents too; HEAD alone is insufficient provenance.
    files = sorted((root / "include").glob("*.h*")) + [root / "rvt64/rvt64.cpp", root / "utils/interrupt.cpp"]
    provenance = {
        "root": str(root),
        "revision": subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip(),
        "status": subprocess.check_output(["git", "-C", str(root), "status", "--short"], text=True),
        "sha256": {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest() for p in files},
        "compile_command": command,
        "runner_sha256": hashlib.sha256(source.read_bytes()).hexdigest(),
    }
    (output / "provenance.json").write_text(json.dumps(provenance, indent=2) + "\n")

    def run(row):
        name = row["scenario"]
        directory = artifacts / "vectors" / name
        note = (directory / "cmodel-note.txt").read_text().strip()
        result_dir = output / name
        result_dir.mkdir(exist_ok=True)
        try:
            with (result_dir / "execution.log").open("w") as log:
                subprocess.run([str(runner), str(directory / "input.bin"), str(result_dir / "output.bin")],
                               stdout=log, stderr=subprocess.STDOUT, timeout=15, check=True)
            log = (result_dir / "execution.log").read_text().strip()
            errors = compare(directory, (result_dir / "output.bin").read_bytes())
            if not log.endswith("interrupts=0"):
                errors.append(log)
            status = "PASS" if not errors else "UNSUPPORTED" if note.startswith("unsupported:") else "MISMATCH"
            detail = "; ".join(([note] if note else []) + errors)
        except (OSError, ValueError, subprocess.SubprocessError) as error:
            status, detail = "ERROR", str(error)
        return {**row, "cmodel": status, "cmodel_detail": detail}

    with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as executor:
        results = list(executor.map(run, rtl_rows))
    report = output / "results.csv"
    with report.open("w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rtl_rows[0]) + ["cmodel", "cmodel_detail"])
        writer.writeheader()
        writer.writerows(results)
    counts = Counter(row["cmodel"] for row in results)
    print(f"cmodel {provenance['revision']}: {dict(counts)}")
    print(f"Report: {report}")
    return 1 if counts["ERROR"] or (args.strict and counts["MISMATCH"]) else 0


if __name__ == "__main__":
    raise SystemExit(main())
