#!/usr/bin/env python3

from __future__ import annotations

import argparse
import shutil
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path


PROJECT_ROOT = Path(__file__).resolve().parent.parent
DEFAULT_ROOT = PROJECT_ROOT / "build" / "chiselsim"
DEFAULT_PORT = 4000
DEFAULT_TOKEN = "00000000"
TRACE_NAMES = {"trace.fst", "trace.vcd"}


@dataclass(frozen=True)
class TraceEntry:
    index: int
    label: str
    path: Path


def format_path(path: Path) -> str:
    try:
        return str(path.relative_to(PROJECT_ROOT))
    except ValueError:
        return str(path)


def find_traces(root: Path) -> list[TraceEntry]:
    # Expected layout:
    # build/chiselsim/<Spec>/<Harness>/<Case>/runs/<Run>/workdir-verilator/trace.{fst,vcd}
    entries = []
    paths = sorted(
        (
            path
            for path in root.rglob("trace.*")
            if path.name in TRACE_NAMES and path.parent.name.startswith("workdir-")
        ),
        key=lambda path: (str(path.parent), 0 if path.suffix == ".fst" else 1),
    )
    for index, path in enumerate(paths, start=1):
        relative = path.relative_to(root)
        context = list(relative.parts[:-2])
        run = None
        if "runs" in context:
            runs_index = context.index("runs")
            if runs_index + 1 < len(context):
                run = context[runs_index + 1]
            context = context[:runs_index]
        suffix = path.suffix.removeprefix(".").upper()
        details = f"{suffix}, {run}" if run else suffix
        label = f"{'/'.join(context)} [{details}]"
        entries.append(TraceEntry(index=index, label=label, path=path))
    return entries


def print_entries(entries: list[TraceEntry]) -> None:
    if not entries:
        print(f"未找到 FST/VCD 波形文件：{format_path(DEFAULT_ROOT)}")
        return

    width = len(str(len(entries)))
    for entry in entries:
        print(f"[{entry.index:>{width}}] {entry.label}")
        print(f"    {format_path(entry.path)}")


def resolve_direct_path(target: str) -> Path | None:
    candidate = Path(target).expanduser()
    if not candidate.is_absolute():
        candidate = Path.cwd() / candidate
    if candidate.is_file():
        return candidate.resolve()
    return None


def resolve_target(target: str, entries: list[TraceEntry]) -> Path | None:
    direct_path = resolve_direct_path(target)
    if direct_path is not None:
        return direct_path

    if target.isdigit():
        index = int(target)
        if not (1 <= index <= len(entries)):
            print(f"编号超出范围：{index}", file=sys.stderr)
            return None
        return entries[index - 1].path

    needle = target.lower()
    matches = [
        entry
        for entry in entries
        if needle in entry.label.lower() or needle in format_path(entry.path).lower()
    ]
    if not matches:
        print(f"没有匹配到关键字：{target}", file=sys.stderr)
        return None
    if len(matches) > 1:
        print(f"匹配到多个波形，请使用更具体的关键字或直接传编号：{target}", file=sys.stderr)
        print_entries(matches)
        return None
    return matches[0].path


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="扫描 build/chiselsim 下的 trace.fst/trace.vcd，并使用 surver 打开目标波形。"
    )
    parser.add_argument(
        "target",
        nargs="?",
        help="可选：波形编号、关键字，或直接传入 .fst/.vcd 路径；省略时只列出所有波形。",
    )
    parser.add_argument(
        "--root",
        type=Path,
        default=DEFAULT_ROOT,
        help=f"扫描根目录，默认值：{format_path(DEFAULT_ROOT)}",
    )
    parser.add_argument(
        "--list",
        action="store_true",
        help="只列出波形，不启动 surver。",
    )
    parser.add_argument(
        "--port",
        type=int,
        default=DEFAULT_PORT,
        help=f"surver 端口，默认值：{DEFAULT_PORT}",
    )
    parser.add_argument(
        "--token",
        default=DEFAULT_TOKEN,
        help=f"surver token，默认值：{DEFAULT_TOKEN}",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="只打印将要执行的 surver 命令，不实际启动。",
    )
    return parser


def main() -> int:
    parser = build_parser()
    args = parser.parse_args()

    root = args.root.expanduser().resolve()
    if not root.exists():
        print(f"目录不存在：{root}", file=sys.stderr)
        return 1

    entries = find_traces(root)
    if args.list or args.target is None:
        print_entries(entries)
        return 0 if entries else 1

    target = resolve_target(args.target, entries)
    if target is None:
        return 1

    cmd = [
        "surver",
        str(target),
        "--port",
        str(args.port),
        "--token",
        args.token,
    ]
    print(" ".join(cmd))

    if args.dry_run:
        return 0

    if shutil.which("surver") is None:
        print("未找到 surver，请先确认它已安装并在 PATH 中。", file=sys.stderr)
        return 1

    completed = subprocess.run(cmd, check=False)
    return completed.returncode


if __name__ == "__main__":
    raise SystemExit(main())
