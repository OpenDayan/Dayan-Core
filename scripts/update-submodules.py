#!/usr/bin/env python3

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


def run_git(module_path: Path, args: list[str]) -> None:
    subprocess.run(
        ["git", "-C", str(module_path), *args],
        check=True,
    )


def update_submodules() -> None:
    for module_name, submodules in SUBMODULES_MAP.items():
        module_path = PROJECT_ROOT / module_name

        run_git(module_path, ["submodule", "sync"])

        for submodule in submodules:
            cmd = ["submodule", "update", "--init", "--progress"]
            if submodule is not None:
                cmd.append(submodule)
            run_git(module_path, cmd)


if __name__ == "__main__":
    update_submodules()
