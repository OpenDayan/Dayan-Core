#!/usr/bin/env python3

"""Content-aware driver for Verilator hierarchical units."""

from __future__ import annotations

import argparse
import concurrent.futures
import dataclasses
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import shlex
import subprocess
import sys
import tempfile
from typing import Iterable


CACHE_VERSION = 1
VERILOG_SUFFIXES = {".v", ".sv"}


@dataclasses.dataclass(frozen=True)
class HierUnit:
    module: str
    prefix: str
    mdir: Path
    raw_args: Path
    cached_args: Path
    wrapper_prefixes: frozenset[str]
    is_child: bool

    @property
    def depfile(self) -> Path:
        return self.mdir / f"{self.prefix}__ver.d"

    @property
    def metadata(self) -> Path:
        return self.mdir / f".{self.prefix}.rvtng-cache.json"

    @property
    def makefile(self) -> Path:
        return self.mdir / f"{self.prefix}.mk"

    @property
    def required_outputs(self) -> tuple[Path, ...]:
        return (
            self.makefile,
            self.mdir / f"{self.prefix}.cpp",
            self.mdir / f"{self.prefix}.h",
            self.mdir / f"{self.prefix}__Syms.h",
            self.mdir / f"{self.prefix}_classes.mk",
        )


def _option_value(tokens: list[str], option: str) -> str:
    for index, token in enumerate(tokens[:-1]):
        if token == option:
            return tokens[index + 1]
    raise ValueError(f"Missing {option} in hierarchical response file")


def _has_option(tokens: Iterable[str], option: str) -> bool:
    return option in tokens


def _quote_response_argument(value: str) -> str:
    if re.fullmatch(r"[A-Za-z0-9_./+:,=\-]+", value):
        return value
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _write_if_changed(path: Path, contents: str) -> bool:
    encoded = contents.encode()
    if path.is_file() and path.read_bytes() == encoded:
        return False

    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(dir=path.parent, prefix=f".{path.name}.", delete=False) as output:
        temporary = Path(output.name)
        output.write(encoded)
        output.flush()
        os.fsync(output.fileno())
    try:
        os.replace(temporary, path)
    finally:
        temporary.unlink(missing_ok=True)
    return True


def _prepare_unit(
    raw_args: Path,
    module: str,
    prefix: str,
    mdir: Path,
    sources: list[str],
    wrapper_prefixes: frozenset[str],
) -> HierUnit:
    tokens = [token for line in raw_args.read_text().splitlines() for token in shlex.split(line)]
    if "--top-module" in tokens:
        if _option_value(tokens, "--top-module") != module:
            raise ValueError(f"{raw_args}: top module does not match generated plan")
    else:
        tokens.extend(["--top-module", module])
    if "--prefix" in tokens:
        if _option_value(tokens, "--prefix") != prefix:
            raise ValueError(f"{raw_args}: prefix does not match generated plan")
    else:
        tokens.extend(["--prefix", prefix])
    is_child = _has_option(tokens, "--hierarchical-child")

    if "--make" in tokens:
        make_index = tokens.index("--make")
        if make_index + 1 == len(tokens):
            raise ValueError(f"{raw_args}: --make is missing its value")
        tokens[make_index + 1] = "gmake"
    else:
        tokens.extend(["--make", "gmake"])
    if "-Mdir" in tokens:
        mdir_index = tokens.index("-Mdir")
        if mdir_index + 1 == len(tokens):
            raise ValueError(f"{raw_args}: -Mdir is missing its value")
        tokens[mdir_index + 1] = str(mdir)
    else:
        tokens.extend(["-Mdir", str(mdir)])
    if "+libext+.sv" not in tokens:
        tokens.append("+libext+.sv")
    if "--MP" not in tokens:
        tokens.append("--MP")

    root_sources = [source for source in sources if PurePosixPath(source).name == f"{module}.sv"]
    if len(root_sources) != 1:
        raise ValueError(
            f"{raw_args}: expected exactly one {module}.sv root source, found {root_sources}"
        )

    cached_args = raw_args.with_name(raw_args.name.removesuffix(".f") + ".cached.f")
    _write_if_changed(
        cached_args,
        "\n".join(_quote_response_argument(token) for token in [*sources, *tokens]) + "\n",
    )
    return HierUnit(
        module=module,
        prefix=prefix,
        mdir=mdir,
        raw_args=raw_args,
        cached_args=cached_args,
        wrapper_prefixes=wrapper_prefixes,
        is_child=is_child,
    )


def discover_units(hier_plan: Path) -> list[HierUnit]:
    text = hier_plan.read_text()
    user_classes = {
        match.group(1): shlex.split(match.group(2))
        for match in re.finditer(
            r"^set\((V[A-Za-z0-9_]+)_USER_CLASSES\s*(.*?)\)$", text, re.MULTILINE
        )
    }
    statements = [line for line in text.splitlines() if line.startswith("verilate(")]
    if not statements:
        raise ValueError(f"No hierarchical units found in {hier_plan}")

    plans = []
    for statement in statements:
        tokens = shlex.split(statement)
        if not tokens[0].startswith("verilate("):
            raise ValueError(f"Malformed verilate statement in {hier_plan}")
        prefix = _option_value(tokens, "PREFIX")
        module = _option_value(tokens, "TOP_MODULE")
        mdir = Path(_option_value(tokens, "DIRECTORY")).resolve()
        sources_index = tokens.index("SOURCES") + 1
        args_index = tokens.index("VERILATOR_ARGS")
        sources = tokens[sources_index:args_index]
        raw_arg_names = [
            Path(token.rstrip(")")).name
            for token in tokens[args_index:]
            if re.fullmatch(
                r"V[A-Za-z0-9_]+__hierCMakeArgs\.f", Path(token.rstrip(")")).name
            )
        ]
        if len(raw_arg_names) != 1:
            raise ValueError(f"Cannot identify response file for {module} in {hier_plan}")
        plans.append((module, prefix, mdir, sources, raw_arg_names[0]))

    plan_prefixes = {prefix for _, prefix, _, _, _ in plans}
    units = []
    for module, prefix, mdir, sources, raw_arg_name in plans:
        selected_sources = list(user_classes.get(prefix, []))
        wrapper_prefixes = set()
        for source in sources:
            path = Path(source)
            if path.suffix.lower() not in VERILOG_SUFFIXES:
                selected_sources.append(source)
            elif path.name == f"{module}.sv":
                selected_sources.append(source)
            elif path.parent.name in plan_prefixes:
                selected_sources.append(source)
                wrapper_prefixes.add(path.parent.name)
        units.append(
            _prepare_unit(
                hier_plan.parent / raw_arg_name,
                module,
                prefix,
                mdir,
                selected_sources,
                frozenset(wrapper_prefixes),
            )
        )

    prefixes = {unit.prefix for unit in units}
    if len(prefixes) != len(units):
        raise ValueError("Duplicate hierarchical unit prefixes")
    top_units = [unit for unit in units if not unit.is_child]
    if len(top_units) != 1:
        raise ValueError(f"Expected one top hierarchical unit, found {len(top_units)}")
    for unit in units:
        missing = unit.wrapper_prefixes - prefixes
        if missing:
            raise ValueError(f"{unit.module} references unknown hierarchical wrappers: {sorted(missing)}")
    return units


def _make_words(value: str) -> list[str]:
    return shlex.split(value.replace("\\\n", " "), posix=True)


def parse_depfile(depfile: Path, working_directory: Path) -> tuple[list[Path], list[Path]]:
    text = depfile.read_text()
    if ":" not in text:
        raise ValueError(f"Malformed Verilator depfile: {depfile}")
    targets_text, dependencies_text = text.split(":", 1)

    def resolve(words: list[str]) -> list[Path]:
        resolved = []
        for word in words:
            path = Path(word)
            if not path.is_absolute():
                path = working_directory / path
            resolved.append(path.resolve())
        return resolved

    return resolve(_make_words(targets_text)), resolve(_make_words(dependencies_text))


class ContentDigester:
    def __init__(self) -> None:
        self._file_digests: dict[Path, bytes] = {}

    def _file_digest(self, path: Path) -> bytes:
        if path in self._file_digests:
            return self._file_digests[path]
        digest = hashlib.sha256()
        with path.open("rb") as source:
            for chunk in iter(lambda: source.read(1024 * 1024), b""):
                digest.update(chunk)
        result = digest.digest()
        self._file_digests[path] = result
        return result

    def dependencies(self, paths: Iterable[Path]) -> str:
        digest = hashlib.sha256()
        for path in sorted(set(paths), key=lambda item: str(item)):
            encoded_path = str(path).encode()
            digest.update(len(encoded_path).to_bytes(8, "big"))
            digest.update(encoded_path)
            if path.is_file():
                digest.update(b"F")
                digest.update(self._file_digest(path))
            else:
                digest.update(b"M")
        return digest.hexdigest()


def _load_metadata(unit: HierUnit) -> dict[str, object] | None:
    try:
        value = json.loads(unit.metadata.read_text())
    except (FileNotFoundError, json.JSONDecodeError):
        return None
    if value.get("version") != CACHE_VERSION:
        return None
    return value


def _cache_state(unit: HierUnit, digester: ContentDigester) -> tuple[bool, str]:
    metadata = _load_metadata(unit)
    if metadata is None:
        return False, "no prior content cache"
    try:
        dependencies = [Path(value) for value in metadata["dependencies"]]
        outputs = [Path(value) for value in metadata["outputs"]]
        expected_digest = str(metadata["digest"])
    except (KeyError, TypeError):
        return False, "invalid content cache"
    if (
        not outputs
        or any(not output.exists() for output in outputs)
        or any(not output.is_file() for output in unit.required_outputs)
    ):
        return False, "generated output is missing"
    actual_digest = digester.dependencies([*dependencies, unit.cached_args.resolve()])
    if actual_digest != expected_digest:
        return False, "dependency content changed"
    return True, "dependency content unchanged"


def _update_metadata(
    unit: HierUnit, working_directory: Path, digester: ContentDigester
) -> list[Path]:
    outputs, dependencies = parse_depfile(unit.depfile, working_directory)
    dependencies = sorted(set(dependencies), key=lambda item: str(item))
    outputs = sorted(set(outputs), key=lambda item: str(item))
    digest = digester.dependencies([*dependencies, unit.cached_args.resolve()])
    contents = json.dumps(
        {
            "version": CACHE_VERSION,
            "dependencies": [str(path) for path in dependencies],
            "outputs": [str(path) for path in outputs],
            "digest": digest,
        },
        indent=2,
        sort_keys=True,
    ) + "\n"
    _write_if_changed(unit.metadata, contents)
    return outputs


def _report_cpp_size(unit: HierUnit, outputs: Iterable[Path]) -> None:
    largest_path = None
    largest_lines = 0
    cpp_count = 0
    for path in outputs:
        if path.suffix != ".cpp" or not path.is_file():
            continue
        cpp_count += 1
        lines = 0
        with path.open("rb") as source:
            for chunk in iter(lambda: source.read(1024 * 1024), b""):
                lines += chunk.count(b"\n")
        if lines > largest_lines:
            largest_path = path
            largest_lines = lines
    largest_name = largest_path.name if largest_path is not None else "none"
    print(
        f"[hier-cache] {unit.module}: {cpp_count} C++ files, "
        f"largest {largest_lines} lines ({largest_name})",
        flush=True,
    )


def _remove_compiler_artifacts(unit: HierUnit) -> None:
    for pattern in ("*.o", "*.d", "*.gch"):
        for path in unit.mdir.glob(pattern):
            if path != unit.depfile:
                path.unlink()


def _verilate_unit(
    unit: HierUnit,
    verilator: Path,
    working_directory: Path,
    digester: ContentDigester,
) -> None:
    reusable, reason = _cache_state(unit, digester)
    if reusable:
        print(f"[hier-cache] Reusing {unit.module}: {reason}", flush=True)
        return

    print(f"[hier-cache] Verilating {unit.module}: {reason}", flush=True)
    subprocess.run(
        [str(verilator), "-f", str(unit.cached_args)],
        cwd=working_directory,
        check=True,
    )
    if not unit.depfile.is_file():
        raise RuntimeError(f"Verilator did not produce {unit.depfile}")
    outputs = _update_metadata(unit, working_directory, digester)
    _remove_compiler_artifacts(unit)
    _report_cpp_size(unit, outputs)


def verilate_units(
    units: list[HierUnit],
    verilator: Path,
    working_directory: Path,
    jobs: int,
) -> None:
    top = next(unit for unit in units if not unit.is_child)
    by_prefix = {unit.prefix: unit for unit in units if unit.is_child}
    remaining = set(by_prefix)
    digester = ContentDigester()

    reusable, reason = _cache_state(top, digester)
    if reusable:
        print(f"[hier-cache] Reusing planner-generated {top.module}: {reason}", flush=True)
    else:
        missing = [path for path in top.required_outputs if not path.is_file()]
        if missing:
            raise RuntimeError(
                f"Hierarchy planner did not produce required {top.module} outputs: {missing}"
            )
        _remove_compiler_artifacts(top)
        _update_metadata(top, working_directory, digester)
        print(f"[hier-cache] Refreshed planner-generated {top.module}: {reason}", flush=True)
        _report_cpp_size(top, top.mdir.glob(f"{top.prefix}*.cpp"))

    while remaining:
        ready = [
            by_prefix[prefix]
            for prefix in sorted(remaining)
            if not (by_prefix[prefix].wrapper_prefixes & remaining)
        ]
        if not ready:
            raise RuntimeError(f"Cyclic hierarchical wrapper dependencies: {sorted(remaining)}")
        with concurrent.futures.ThreadPoolExecutor(max_workers=min(jobs, len(ready))) as executor:
            futures = [
                executor.submit(_verilate_unit, unit, verilator, working_directory, digester)
                for unit in ready
            ]
            for future in futures:
                future.result()
        remaining.difference_update(unit.prefix for unit in ready)


def write_native_build_makefile(units: list[HierUnit], output: Path) -> None:
    top = next(unit for unit in units if not unit.is_child)
    children = sorted((unit for unit in units if unit.is_child), key=lambda unit: unit.prefix)
    child_targets = [f"build_{unit.prefix}" for unit in children]
    lines = [
        "# Generated by verilator_hier_cache.py",
        ".PHONY: all build_top " + " ".join(child_targets),
        "all: build_top",
        "build_top: " + " ".join(child_targets),
        f'\t+$(MAKE) -C "{top.mdir}" -f "{top.makefile.name}"',
    ]
    for target, unit in zip(child_targets, children):
        lines.extend(
            [
                f"{target}:",
                f'\t+$(MAKE) -C "{unit.mdir}" -f "{unit.makefile.name}" VM_PREFIX="{unit.prefix}"',
            ]
        )
    _write_if_changed(output, "\n".join(lines) + "\n")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hier-plan", type=Path, required=True)
    parser.add_argument("--rtl-dir", type=Path, required=True)
    parser.add_argument("--verilator", type=Path, required=True)
    parser.add_argument("--jobs", type=int, required=True)
    parser.add_argument("--native-build-make", type=Path, required=True)
    args = parser.parse_args(argv)
    if args.jobs < 1:
        parser.error("--jobs must be positive")

    try:
        units = discover_units(args.hier_plan.resolve())
        verilate_units(units, args.verilator.resolve(), args.rtl_dir.resolve(), args.jobs)
        write_native_build_makefile(units, args.native_build_make.resolve())
    except (OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as error:
        print(f"hierarchical cache driver failed: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
