#!/usr/bin/env python3

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
import subprocess


SUBMODULES_MAP = {
    "./": [None],
    "dependencies/rocket-chip": [
        "dependencies/cde",
        "dependencies/diplomacy",
        "dependencies/hardfloat",
    ],
    "dependencies/xs-utils": [],
    "csrc/DRAMsim3": [None],
}

PROJECT_ROOT = Path(__file__).resolve().parent.parent


@dataclass(frozen=True)
class GitmodulesEntry:
    name: str
    path: str
    url: str
    branch: str | None


def run(args: list[str], cwd: Path = PROJECT_ROOT) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        args,
        cwd=str(cwd),
        check=True,
        text=True,
        stdout=subprocess.PIPE,
    )


def run_git(module_path: Path, args: list[str]) -> None:
    subprocess.run(
        ["git", "-C", str(module_path), *args],
        check=True,
    )


def git_output(args: list[str], cwd: Path = PROJECT_ROOT) -> str:
    return run(["git", *args], cwd).stdout


def gitmodules_entries() -> list[GitmodulesEntry]:
    output = git_output(
        [
            "config",
            "--file",
            str(PROJECT_ROOT / ".gitmodules"),
            "--get-regexp",
            r"^submodule\..*\.(path|url|branch)$",
        ]
    )
    entries: dict[str, dict[str, str]] = {}
    for line in output.splitlines():
        key, value = line.split(maxsplit=1)
        _, name, field = key.split(".", maxsplit=2)
        entries.setdefault(name, {})[field] = value

    result: list[GitmodulesEntry] = []
    for name, values in entries.items():
        if "path" not in values or "url" not in values:
            raise RuntimeError(f"Incomplete .gitmodules entry: {name}")
        result.append(
            GitmodulesEntry(
                name=name,
                path=values["path"],
                url=values["url"],
                branch=values.get("branch"),
            )
        )
    return result


def indexed_submodule_paths() -> set[str]:
    output = git_output(["ls-files", "--stage"])
    paths: set[str] = set()
    for line in output.splitlines():
        fields = line.split()
        if len(fields) >= 4 and fields[0] == "160000":
            paths.add(fields[3])
    return paths


def update_gitmodules_checkout(entry: GitmodulesEntry) -> None:
    checkout_path = PROJECT_ROOT / entry.path
    branch = entry.branch or "HEAD"

    if not checkout_path.exists():
        cmd = ["git", "clone", "--progress"]
        if entry.branch is not None:
            cmd += ["--branch", entry.branch]
        cmd += [entry.url, str(checkout_path)]
        subprocess.run(cmd, cwd=str(PROJECT_ROOT), check=True)
        return

    if not (checkout_path / ".git").exists():
        raise RuntimeError(
            f"{entry.path} exists but is not a Git checkout; remove it or fix .gitmodules"
        )

    run_git(checkout_path, ["remote", "set-url", "origin", entry.url])
    run_git(checkout_path, ["fetch", "--progress", "origin"])

    if entry.branch is not None:
        run_git(checkout_path, ["checkout", entry.branch])
        run_git(checkout_path, ["merge", "--ff-only", f"origin/{entry.branch}"])


def update_indexed_submodules() -> None:
    for module_name, submodules in SUBMODULES_MAP.items():
        module_path = PROJECT_ROOT / module_name

        run_git(module_path, ["submodule", "sync"])

        for submodule in submodules:
            cmd = ["submodule", "update", "--init", "--progress"]
            if submodule is not None:
                cmd.append(submodule)
            run_git(module_path, cmd)


def update_declared_checkouts() -> None:
    indexed_paths = indexed_submodule_paths()
    for entry in gitmodules_entries():
        if entry.path not in indexed_paths:
            update_gitmodules_checkout(entry)


def update_submodules() -> None:
    update_indexed_submodules()
    update_declared_checkouts()


if __name__ == "__main__":
    update_submodules()
