#!/usr/bin/env python3
"""Extract an MBIST pipeline/SRAM tree from generated Verilog RTL.

The parser uses only the Python standard library. It handles the named-port
structural Verilog emitted by CIRCT/firtool and follows MBIST signals through
intermediate module boundaries.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from dataclasses import dataclass, field
import json
from pathlib import Path
import re
import sys
from typing import Iterable, Iterator, Sequence


RTL_SUFFIXES = {".v", ".sv"}
DEFAULT_SRAM_REGEX = r"(?i)(?:sram_array|generic_ram)"
CUSTOM_PIPELINE_NAME_RE = re.compile(
    r"(?i)(?:mbist|mbits).*pip|pip.*(?:mbist|mbits)"
)

COMMENT_OR_STRING_RE = re.compile(
    r'"(?:\\.|[^"\\])*"|//[^\n]*|/\*.*?\*/',
    re.DOTALL,
)
TOKEN_RE = re.compile(
    r"""
    \\[^\s]+                               # escaped identifier
    |[A-Za-z_$][A-Za-z0-9_$]*             # normal identifier/keyword
    |(?:\d[\d_]*)?'[sS]?[bBoOdDhH][0-9a-fA-F_xXzZ?]+ # based number
    |\d[\d_]*                              # decimal number
    |===|!==|==|!=|<=|>=|&&|\|\||<<|>>|::|->|=>|\+\+|--|\*\*
    |[^\s]                                 # punctuation/operator
    """,
    re.VERBOSE,
)
NORMAL_IDENTIFIER_RE = re.compile(r"^[A-Za-z_$][A-Za-z0-9_$]*$")

PORT_TYPE_WORDS = {
    "input", "output", "inout", "ref", "wire", "wand", "wor", "tri",
    "tri0", "tri1", "supply0", "supply1", "reg", "logic", "bit",
    "byte", "shortint", "int", "longint", "integer", "time", "signed",
    "unsigned", "var", "const", "automatic", "static",
}
NON_IDENTIFIER_WORDS = PORT_TYPE_WORDS | {
    "assign", "always", "always_comb", "always_ff", "always_latch",
    "begin", "end", "if", "else", "for", "foreach", "while", "case",
    "casex", "casez", "endcase", "generate", "endgenerate", "function",
    "endfunction", "task", "endtask", "module", "endmodule", "parameter",
    "localparam", "genvar", "typedef", "struct", "union", "enum", "return",
}


class MbistTreeError(RuntimeError):
    """Expected, user-facing failure."""


def blank_match(match: re.Match[str]) -> str:
    """Remove a comment/string while retaining line numbers."""

    return "".join("\n" if char == "\n" else " " for char in match.group(0))


def clean_verilog(text: str) -> str:
    return COMMENT_OR_STRING_RE.sub(blank_match, text)


def normalize_token(token: str) -> str:
    return token[1:] if token.startswith("\\") else token


def lex(text: str) -> list[str]:
    return [normalize_token(match.group(0)) for match in TOKEN_RE.finditer(text)]


def token_matches(text: str) -> Iterator[re.Match[str]]:
    return TOKEN_RE.finditer(text)


def is_identifier(token: str) -> bool:
    return bool(NORMAL_IDENTIFIER_RE.fullmatch(token)) and token not in NON_IDENTIFIER_WORDS


def split_top_level(tokens: Sequence[str], separator: str = ",") -> list[list[str]]:
    parts: list[list[str]] = []
    current: list[str] = []
    paren = bracket = brace = 0
    for token in tokens:
        if token == "(":
            paren += 1
        elif token == ")":
            paren -= 1
        elif token == "[":
            bracket += 1
        elif token == "]":
            bracket -= 1
        elif token == "{":
            brace += 1
        elif token == "}":
            brace -= 1

        if token == separator and paren == bracket == brace == 0:
            parts.append(current)
            current = []
        else:
            current.append(token)
    parts.append(current)
    return parts


def remove_bracket_groups(tokens: Sequence[str]) -> list[str]:
    result: list[str] = []
    depth = 0
    for token in tokens:
        if token == "[":
            depth += 1
            continue
        if token == "]":
            depth = max(depth - 1, 0)
            continue
        if depth == 0:
            result.append(token)
    return result


def parse_port_names(port_tokens: Sequence[str]) -> tuple[str, ...]:
    ports: list[str] = []
    seen: set[str] = set()
    for segment in split_top_level(port_tokens):
        if "=" in segment:
            segment = segment[: segment.index("=")]
        candidates = [
            token
            for token in remove_bracket_groups(segment)
            if is_identifier(token) and token not in PORT_TYPE_WORDS
        ]
        if not candidates:
            continue
        port = candidates[-1]
        if port not in seen:
            ports.append(port)
            seen.add(port)
    return tuple(ports)


@dataclass
class InstanceDef:
    module: str
    name: str
    connections: dict[str, str | None]


@dataclass(frozen=True)
class Slot:
    kind: str
    key: str
    anchor_port: str

    @property
    def display_name(self) -> str:
        if self.kind == "pipeline":
            return f"toNextPipeline_{self.key}" if self.key.isdigit() else self.key
        return f"toSRAM_{self.key}" if self.key.isdigit() else self.key


@dataclass
class PipelineSchema:
    next_slots: list[Slot]
    sram_slots: list[Slot]


@dataclass
class ModuleDef:
    name: str
    ports: tuple[str, ...]
    body: str
    source: Path
    instances: list[InstanceDef] = field(default_factory=list)
    aliases: list[tuple[str, str]] = field(default_factory=list)
    pipeline_schema: PipelineSchema | None = None


def consume_balanced(
    iterator: Iterator[re.Match[str]],
    opener: str,
    closer: str,
) -> tuple[list[str], re.Match[str]]:
    depth = 1
    contents: list[str] = []
    for match in iterator:
        token = normalize_token(match.group(0))
        if token == opener:
            depth += 1
        elif token == closer:
            depth -= 1
            if depth == 0:
                return contents, match
        contents.append(token)
    raise MbistTreeError(f"unterminated {opener}{closer} group in module header")


def extract_modules(text: str, source: Path) -> list[ModuleDef]:
    """Extract module headers and bodies without retaining a full-file token list."""

    modules: list[ModuleDef] = []
    iterator = iter(token_matches(text))
    for match in iterator:
        if normalize_token(match.group(0)) != "module":
            continue

        name_match = next(iterator, None)
        name_token = ""
        while name_match is not None:
            name_token = normalize_token(name_match.group(0))
            if name_token not in {"automatic", "static"}:
                break
            name_match = next(iterator, None)
        if name_match is None or not is_identifier(name_token):
            raise MbistTreeError(f"cannot parse a module name in {source}")
        module_name = name_token

        port_tokens: list[str] = []
        saw_port_list = False
        in_import = False
        body_start: int | None = None

        for header_match in iterator:
            token = normalize_token(header_match.group(0))
            if in_import:
                if token == ";":
                    in_import = False
                continue
            if token == "import" and not saw_port_list:
                in_import = True
                continue
            if token == "#" and not saw_port_list:
                open_match = next(iterator, None)
                if open_match is None or normalize_token(open_match.group(0)) != "(":
                    raise MbistTreeError(
                        f"cannot parse parameter list of module {module_name} in {source}"
                    )
                consume_balanced(iterator, "(", ")")
                continue
            if token == "(" and not saw_port_list:
                port_tokens, _ = consume_balanced(iterator, "(", ")")
                saw_port_list = True
                continue
            if token == ";":
                body_start = header_match.end()
                break

        if body_start is None:
            raise MbistTreeError(f"unterminated header of module {module_name} in {source}")

        end_match: re.Match[str] | None = None
        for body_match in iterator:
            if normalize_token(body_match.group(0)) == "endmodule":
                end_match = body_match
                break
        if end_match is None:
            raise MbistTreeError(f"missing endmodule for {module_name} in {source}")

        modules.append(
            ModuleDef(
                name=module_name,
                ports=parse_port_names(port_tokens),
                body=text[body_start : end_match.start()],
                source=source,
            )
        )
    return modules


def find_matching(tokens: Sequence[str], start: int, opener: str, closer: str) -> int:
    if start >= len(tokens) or tokens[start] != opener:
        raise ValueError(f"token {start} is not {opener}")
    depth = 1
    for index in range(start + 1, len(tokens)):
        if tokens[index] == opener:
            depth += 1
        elif tokens[index] == closer:
            depth -= 1
            if depth == 0:
                return index
    raise ValueError(f"unterminated {opener}{closer} group")


def strip_outer_parentheses(tokens: Sequence[str]) -> list[str]:
    result = list(tokens)
    while len(result) >= 2 and result[0] == "(" and result[-1] == ")":
        try:
            close = find_matching(result, 0, "(", ")")
        except ValueError:
            break
        if close != len(result) - 1:
            break
        result = result[1:-1]
    return result


def simple_signal(tokens: Sequence[str]) -> str | None:
    stripped = strip_outer_parentheses(tokens)
    if len(stripped) == 1 and is_identifier(stripped[0]):
        return stripped[0]
    return None


def parse_named_connections(tokens: Sequence[str]) -> dict[str, str | None]:
    connections: dict[str, str | None] = {}
    for segment in split_top_level(tokens):
        if not segment:
            continue
        if len(segment) == 2 and segment[0] == "." and is_identifier(segment[1]):
            connections[segment[1]] = segment[1]
            continue
        if len(segment) < 4 or segment[0] != "." or not is_identifier(segment[1]):
            continue
        if segment[2] != "(" or segment[-1] != ")":
            continue
        try:
            if find_matching(segment, 2, "(", ")") != len(segment) - 1:
                continue
        except ValueError:
            continue
        connections[segment[1]] = simple_signal(segment[3:-1])
    return connections


def skip_dimensions(tokens: Sequence[str], index: int) -> int:
    while index < len(tokens) and tokens[index] == "[":
        try:
            index = find_matching(tokens, index, "[", "]") + 1
        except ValueError:
            return len(tokens)
    return index


def parse_instances(tokens: Sequence[str], known_modules: set[str]) -> list[InstanceDef]:
    instances: list[InstanceDef] = []
    index = 0
    while index < len(tokens):
        module_name = tokens[index]
        if module_name not in known_modules:
            index += 1
            continue

        cursor = index + 1
        if cursor < len(tokens) and tokens[cursor] == "#":
            cursor += 1
            if cursor >= len(tokens) or tokens[cursor] != "(":
                index += 1
                continue
            try:
                cursor = find_matching(tokens, cursor, "(", ")") + 1
            except ValueError:
                index += 1
                continue

        parsed_any = False
        while cursor < len(tokens) and is_identifier(tokens[cursor]):
            instance_name = tokens[cursor]
            cursor = skip_dimensions(tokens, cursor + 1)
            if cursor >= len(tokens) or tokens[cursor] != "(":
                break
            try:
                close = find_matching(tokens, cursor, "(", ")")
            except ValueError:
                break
            connections = parse_named_connections(tokens[cursor + 1 : close])
            instances.append(
                InstanceDef(module=module_name, name=instance_name, connections=connections)
            )
            parsed_any = True
            cursor = close + 1
            if cursor < len(tokens) and tokens[cursor] == ",":
                cursor += 1
                continue
            break

        if parsed_any:
            while cursor < len(tokens) and tokens[cursor] != ";":
                cursor += 1
            index = cursor + 1
        else:
            index += 1
    return instances


def top_level_equals(tokens: Sequence[str]) -> int | None:
    paren = bracket = brace = 0
    for index, token in enumerate(tokens):
        if token == "(":
            paren += 1
        elif token == ")":
            paren -= 1
        elif token == "[":
            bracket += 1
        elif token == "]":
            bracket -= 1
        elif token == "{":
            brace += 1
        elif token == "}":
            brace -= 1
        elif token == "=" and paren == bracket == brace == 0:
            return index
    return None


def find_statement_end(tokens: Sequence[str], start: int) -> int | None:
    paren = bracket = brace = 0
    for index in range(start, len(tokens)):
        token = tokens[index]
        if token == "(":
            paren += 1
        elif token == ")":
            paren -= 1
        elif token == "[":
            bracket += 1
        elif token == "]":
            bracket -= 1
        elif token == "{":
            brace += 1
        elif token == "}":
            brace -= 1
        elif token == ";" and paren == bracket == brace == 0:
            return index
    return None


def declaration_lhs_name(tokens: Sequence[str]) -> str | None:
    candidates = [
        token
        for token in remove_bracket_groups(tokens)
        if is_identifier(token) and token not in PORT_TYPE_WORDS
    ]
    return candidates[-1] if candidates else None


def parse_aliases(tokens: Sequence[str]) -> list[tuple[str, str]]:
    aliases: list[tuple[str, str]] = []
    index = 0
    declaration_words = {"wire", "tri", "tri0", "tri1", "wand", "wor", "logic"}
    while index < len(tokens):
        token = tokens[index]
        if token == "assign":
            end = find_statement_end(tokens, index + 1)
            if end is None:
                break
            statement = tokens[index + 1 : end]
            equals = top_level_equals(statement)
            if equals is not None:
                lhs = simple_signal(statement[:equals])
                rhs = simple_signal(statement[equals + 1 :])
                if lhs is not None and rhs is not None and lhs != rhs:
                    aliases.append((lhs, rhs))
            index = end + 1
            continue

        if token in declaration_words:
            end = find_statement_end(tokens, index + 1)
            if end is None:
                break
            statement = tokens[index + 1 : end]
            for declarator in split_top_level(statement):
                equals = top_level_equals(declarator)
                if equals is None:
                    continue
                lhs = declaration_lhs_name(declarator[:equals])
                rhs = simple_signal(declarator[equals + 1 :])
                if lhs is not None and rhs is not None and lhs != rhs:
                    aliases.append((lhs, rhs))
            index = end + 1
            continue
        index += 1
    return aliases


def natural_key(value: str) -> tuple[object, ...]:
    return tuple(
        int(part) if part.isdigit() else part.lower()
        for part in re.split(r"(\d+)", value)
    )


def detect_pipeline_schema(module: ModuleDef) -> PipelineSchema | None:
    ports = set(module.ports)
    if "mbist_array" not in ports:
        return None

    generic_next: list[Slot] = []
    generic_sram: list[Slot] = []
    custom_next: list[Slot] = []
    custom_sram: list[Slot] = []

    for port in module.ports:
        match = re.fullmatch(r"toNextPipeline_(\d+)_array", port)
        if match:
            generic_next.append(Slot("pipeline", match.group(1), port))
            continue
        match = re.fullmatch(r"toSRAM_(\d+)_re", port)
        if match:
            generic_sram.append(Slot("sram", match.group(1), port))
            continue
        match = re.fullmatch(r"p_(.+)_array", port)
        if match:
            custom_next.append(Slot("pipeline", match.group(1), port))
            continue
        match = re.fullmatch(r"s_(.+)_re", port)
        if match:
            custom_sram.append(Slot("sram", match.group(1), port))

    if generic_next or generic_sram:
        return PipelineSchema(
            next_slots=sorted(generic_next, key=lambda slot: int(slot.key)),
            sram_slots=sorted(generic_sram, key=lambda slot: int(slot.key)),
        )
    if (custom_next or custom_sram) and CUSTOM_PIPELINE_NAME_RE.search(module.name):
        return PipelineSchema(
            next_slots=custom_next,
            sram_slots=custom_sram,
        )
    return None


def is_direct_sram_endpoint(ports: Iterable[str]) -> bool:
    port_set = set(ports)
    direct = {"mbist_re", "mbist_we", "mbist_addr"}
    bore = {"mbist_bore_re", "mbist_bore_we", "mbist_bore_addr"}
    return direct <= port_set or bore <= port_set


def endpoint_re_ports(ports: Iterable[str]) -> tuple[str, ...]:
    port_set = set(ports)
    result: list[str] = []
    if "mbist_re" in port_set:
        result.append("mbist_re")
    if "mbist_bore_re" in port_set:
        result.append("mbist_bore_re")
    return tuple(result)


def parse_filelist_sources(rtl_dir: Path) -> list[Path]:
    ordered: list[Path] = []
    seen: set[Path] = set()
    filelists = sorted(rtl_dir.glob("*.f")) + sorted(rtl_dir.glob("*.flist"))
    for filelist in filelists:
        try:
            lines = filelist.read_text(encoding="utf-8", errors="replace").splitlines()
        except OSError:
            continue
        for line in lines:
            line = line.split("//", 1)[0].split("#", 1)[0].strip()
            if not line or line.startswith(("+", "-")):
                continue
            for word in line.split():
                candidate = Path(word)
                if candidate.suffix.lower() not in RTL_SUFFIXES:
                    continue
                if not candidate.is_absolute():
                    candidate = filelist.parent / candidate
                try:
                    resolved = candidate.resolve()
                except OSError:
                    continue
                if resolved.is_file() and resolved not in seen:
                    ordered.append(resolved)
                    seen.add(resolved)
    return ordered


def discover_sources(path: Path) -> tuple[list[Path], list[Path]]:
    if path.is_file():
        if path.suffix.lower() not in RTL_SUFFIXES:
            raise MbistTreeError(f"not a Verilog source: {path}")
        resolved = path.resolve()
        return [resolved], [resolved]
    if not path.is_dir():
        raise MbistTreeError(f"RTL path does not exist or is not a directory: {path}")

    filelist_order = parse_filelist_sources(path)
    sources = {
        source.resolve()
        for source in path.rglob("*")
        if source.is_file() and source.suffix.lower() in RTL_SUFFIXES
    }
    ordered: list[Path] = []
    seen: set[Path] = set()
    for source in filelist_order:
        if source in sources and source not in seen:
            ordered.append(source)
            seen.add(source)
    for source in sorted(sources, key=lambda item: str(item)):
        if source not in seen:
            ordered.append(source)
            seen.add(source)
    if not ordered:
        raise MbistTreeError(f"no .v/.sv files found under {path}")
    return ordered, filelist_order


def load_modules(sources: Sequence[Path]) -> tuple[dict[str, ModuleDef], list[str]]:
    modules: dict[str, ModuleDef] = {}
    warnings: list[str] = []
    for source in sources:
        try:
            text = source.read_text(encoding="utf-8", errors="replace")
        except OSError as error:
            raise MbistTreeError(f"cannot read {source}: {error}") from error
        for module in extract_modules(clean_verilog(text), source):
            previous = modules.get(module.name)
            if previous is not None:
                warnings.append(
                    f"duplicate module {module.name}: keeping {previous.source}, ignoring {source}"
                )
                continue
            modules[module.name] = module

    known_modules = set(modules)
    for module in modules.values():
        tokens = lex(module.body)
        module.instances = parse_instances(tokens, known_modules)
        module.aliases = parse_aliases(tokens)
        module.pipeline_schema = detect_pipeline_schema(module)
        module.body = ""
    return modules, warnings


def module_reaches_pipeline(
    module_name: str,
    modules: dict[str, ModuleDef],
    memo: dict[str, bool],
    active: set[str],
) -> bool:
    if module_name in memo:
        return memo[module_name]
    if module_name in active:
        return False
    active.add(module_name)
    module = modules[module_name]
    result = module.pipeline_schema is not None or any(
        instance.module in modules
        and module_reaches_pipeline(instance.module, modules, memo, active)
        for instance in module.instances
    )
    active.remove(module_name)
    memo[module_name] = result
    return result


def infer_tops(
    modules: dict[str, ModuleDef],
    explicit_tops: Sequence[str],
    filelist_order: Sequence[Path],
) -> tuple[list[str], list[str]]:
    warnings: list[str] = []
    if explicit_tops:
        missing = [top for top in explicit_tops if top not in modules]
        if missing:
            raise MbistTreeError(
                "top module(s) not found: " + ", ".join(sorted(missing))
            )
        return list(dict.fromkeys(explicit_tops)), warnings

    instantiated = {
        instance.module
        for module in modules.values()
        for instance in module.instances
        if instance.module in modules
    }
    memo: dict[str, bool] = {}
    candidates = [
        name
        for name in modules
        if name not in instantiated
        and module_reaches_pipeline(name, modules, memo, set())
    ]
    if not candidates:
        candidates = [
            name for name, module in modules.items() if module.pipeline_schema is not None
        ]
    if not candidates:
        raise MbistTreeError("no MBIST pipeline module was found")
    if len(candidates) == 1:
        return candidates, warnings

    source_rank = {source.resolve(): rank for rank, source in enumerate(filelist_order)}
    ranked = sorted(
        candidates,
        key=lambda name: source_rank.get(modules[name].source.resolve(), -1),
        reverse=True,
    )
    best_rank = source_rank.get(modules[ranked[0]].source.resolve(), -1)
    best = [
        name
        for name in ranked
        if source_rank.get(modules[name].source.resolve(), -1) == best_rank
    ]
    if best_rank >= 0 and len(best) == 1:
        warnings.append(
            "multiple top candidates found; selected the last filelist candidate "
            f"{best[0]} (use --top to override)"
        )
        return best, warnings

    warnings.append(
        "multiple top candidates found; elaborating all of them: "
        + ", ".join(sorted(candidates, key=natural_key))
    )
    return sorted(candidates, key=natural_key), warnings


class UnionFind:
    def __init__(self) -> None:
        self.parent: list[int] = []
        self.rank: list[int] = []

    def add(self) -> int:
        node = len(self.parent)
        self.parent.append(node)
        self.rank.append(0)
        return node

    def find(self, node: int) -> int:
        parent = self.parent[node]
        if parent != node:
            self.parent[node] = self.find(parent)
        return self.parent[node]

    def union(self, left: int, right: int) -> None:
        left_root = self.find(left)
        right_root = self.find(right)
        if left_root == right_root:
            return
        if self.rank[left_root] < self.rank[right_root]:
            left_root, right_root = right_root, left_root
        self.parent[right_root] = left_root
        if self.rank[left_root] == self.rank[right_root]:
            self.rank[left_root] += 1


@dataclass
class Scope:
    id: int
    module: str
    instance_name: str
    parent: int | None
    depth: int
    path: str
    ports: tuple[str, ...]
    children: list[int] = field(default_factory=list)


class ElaboratedDesign:
    def __init__(self, modules: dict[str, ModuleDef], max_instances: int) -> None:
        self.modules = modules
        self.max_instances = max_instances
        self.scopes: list[Scope] = []
        self.root_scopes: list[int] = []
        self.nodes: dict[tuple[int, str], int] = {}
        self.uf = UnionFind()
        self.warnings: list[str] = []

    def node(self, scope_id: int, signal: str) -> int:
        key = (scope_id, signal)
        node = self.nodes.get(key)
        if node is None:
            node = self.uf.add()
            self.nodes[key] = node
        return node

    def add_scope(
        self,
        module_name: str,
        instance_name: str,
        parent: int | None,
        path: str,
        connected_ports: Iterable[str],
    ) -> int:
        if len(self.scopes) >= self.max_instances:
            raise MbistTreeError(
                f"instance limit ({self.max_instances}) exceeded; "
                "raise it with --max-instances if the hierarchy is expected"
            )
        module = self.modules.get(module_name)
        ports = module.ports if module is not None else tuple(connected_ports)
        scope_id = len(self.scopes)
        depth = 0 if parent is None else self.scopes[parent].depth + 1
        self.scopes.append(
            Scope(
                id=scope_id,
                module=module_name,
                instance_name=instance_name,
                parent=parent,
                depth=depth,
                path=path,
                ports=ports,
            )
        )
        if parent is not None:
            self.scopes[parent].children.append(scope_id)
        return scope_id

    def elaborate(self, tops: Sequence[str]) -> None:
        for top in tops:
            root = self.add_scope(top, top, None, top, self.modules[top].ports)
            self.root_scopes.append(root)
            self._elaborate_scope(root, ())

    def _elaborate_scope(self, scope_id: int, module_stack: tuple[str, ...]) -> None:
        scope = self.scopes[scope_id]
        module = self.modules.get(scope.module)
        if module is None:
            return
        if scope.module in module_stack:
            self.warnings.append(
                f"recursive module hierarchy stopped at {scope.path} ({scope.module})"
            )
            return

        for left, right in module.aliases:
            self.uf.union(self.node(scope_id, left), self.node(scope_id, right))

        next_stack = (*module_stack, scope.module)
        sibling_names: dict[str, int] = defaultdict(int)
        for instance in module.instances:
            duplicate_index = sibling_names[instance.name]
            sibling_names[instance.name] += 1
            display_name = (
                instance.name
                if duplicate_index == 0
                else f"{instance.name}$dup{duplicate_index}"
            )
            child_path = f"{scope.path}.{display_name}"
            child = self.add_scope(
                instance.module,
                display_name,
                scope_id,
                child_path,
                instance.connections,
            )
            for port, parent_signal in instance.connections.items():
                if parent_signal is None:
                    continue
                self.uf.union(
                    self.node(scope_id, parent_signal),
                    self.node(child, port),
                )
            self._elaborate_scope(child, next_stack)

    def component(self, scope_id: int, signal: str) -> int:
        return self.uf.find(self.node(scope_id, signal))

    def is_ancestor(self, ancestor: int, descendant: int) -> bool:
        current = self.scopes[descendant].parent
        while current is not None:
            if current == ancestor:
                return True
            current = self.scopes[current].parent
        return False


@dataclass
class TreeChild:
    kind: str
    slot: str
    target_scope: int | None = None
    unresolved_name: str | None = None


@dataclass
class TreeGraph:
    design: ElaboratedDesign
    pipeline_children: dict[int, list[TreeChild]]
    roots: list[int]
    pipeline_scopes: list[int]
    sram_leaf_scopes: set[int]
    unresolved_count: int
    warnings: list[str]


def nearest_sram_macro_scopes(
    design: ElaboratedDesign,
    endpoint_scope: int,
    sram_pattern: re.Pattern[str],
) -> list[int]:
    matches: list[int] = []

    def visit(scope_id: int) -> None:
        scope = design.scopes[scope_id]
        if sram_pattern.search(scope.module):
            matches.append(scope_id)
            return
        for child in scope.children:
            visit(child)

    visit(endpoint_scope)
    return matches or [endpoint_scope]


def reduce_to_deepest(design: ElaboratedDesign, scopes: Iterable[int]) -> list[int]:
    unique = sorted(set(scopes), key=lambda scope_id: design.scopes[scope_id].path)
    return [
        scope_id
        for scope_id in unique
        if not any(
            scope_id != other and design.is_ancestor(scope_id, other)
            for other in unique
        )
    ]


def build_tree_graph(
    design: ElaboratedDesign,
    sram_pattern: re.Pattern[str],
) -> TreeGraph:
    pipeline_scopes = [
        scope.id
        for scope in design.scopes
        if (module := design.modules.get(scope.module)) is not None
        and module.pipeline_schema is not None
    ]
    if not pipeline_scopes:
        raise MbistTreeError("no MBIST pipeline instance exists under the selected top(s)")

    pipelines_by_input_component: dict[int, list[int]] = defaultdict(list)
    for scope_id in pipeline_scopes:
        scope = design.scopes[scope_id]
        if "mbist_array" in scope.ports:
            pipelines_by_input_component[
                design.component(scope_id, "mbist_array")
            ].append(scope_id)

    endpoints_by_re_component: dict[int, list[int]] = defaultdict(list)
    for scope in design.scopes:
        if not is_direct_sram_endpoint(scope.ports):
            continue
        for re_port in endpoint_re_ports(scope.ports):
            endpoints_by_re_component[
                design.component(scope.id, re_port)
            ].append(scope.id)

    children: dict[int, list[TreeChild]] = defaultdict(list)
    child_pipeline_ids: set[int] = set()
    sram_leaf_scopes: set[int] = set()
    warnings: list[str] = []
    unresolved_count = 0

    for pipeline_scope in pipeline_scopes:
        module = design.modules[design.scopes[pipeline_scope].module]
        schema = module.pipeline_schema
        assert schema is not None

        for slot in schema.next_slots:
            component = design.component(pipeline_scope, slot.anchor_port)
            candidates = [
                candidate
                for candidate in pipelines_by_input_component.get(component, [])
                if candidate != pipeline_scope
            ]
            candidates = reduce_to_deepest(design, candidates)
            if not candidates:
                children[pipeline_scope].append(
                    TreeChild(
                        kind="unresolved_pipeline",
                        slot=slot.display_name,
                        unresolved_name=slot.key,
                    )
                )
                unresolved_count += 1
                continue
            if len(candidates) > 1:
                warnings.append(
                    f"{design.scopes[pipeline_scope].path}.{slot.anchor_port} "
                    f"matches multiple child pipelines: "
                    + ", ".join(design.scopes[item].path for item in candidates)
                )
            for candidate in candidates:
                children[pipeline_scope].append(
                    TreeChild("pipeline", slot.display_name, target_scope=candidate)
                )
                child_pipeline_ids.add(candidate)

        for slot in schema.sram_slots:
            component = design.component(pipeline_scope, slot.anchor_port)
            endpoints = reduce_to_deepest(
                design,
                endpoints_by_re_component.get(component, []),
            )
            leaves: list[int] = []
            for endpoint in endpoints:
                leaves.extend(nearest_sram_macro_scopes(design, endpoint, sram_pattern))
            leaves = sorted(
                set(leaves), key=lambda item: natural_key(design.scopes[item].path)
            )
            if not leaves:
                children[pipeline_scope].append(
                    TreeChild(
                        kind="unresolved_sram",
                        slot=slot.display_name,
                        unresolved_name=slot.key,
                    )
                )
                unresolved_count += 1
                continue
            for leaf in leaves:
                children[pipeline_scope].append(
                    TreeChild("sram", slot.display_name, target_scope=leaf)
                )
                sram_leaf_scopes.add(leaf)

    roots = sorted(
        set(pipeline_scopes) - child_pipeline_ids,
        key=lambda item: natural_key(design.scopes[item].path),
    )
    if not roots:
        warnings.append("pipeline graph has no root; displaying every pipeline instance")
        roots = sorted(pipeline_scopes, key=lambda item: natural_key(design.scopes[item].path))

    return TreeGraph(
        design=design,
        pipeline_children=children,
        roots=roots,
        pipeline_scopes=pipeline_scopes,
        sram_leaf_scopes=sram_leaf_scopes,
        unresolved_count=unresolved_count,
        warnings=warnings,
    )


def scope_label(
    graph: TreeGraph,
    scope_id: int,
    kind: str,
    show_module_types: bool,
) -> str:
    scope = graph.design.scopes[scope_id]
    marker = "PIPE" if kind == "pipeline" else "SRAM"
    label = f"[{marker}] {scope.path}"
    if show_module_types:
        label += f" ({scope.module})"
    return label


def child_label(
    graph: TreeGraph,
    child: TreeChild,
    show_module_types: bool,
) -> str:
    edge = f"[{child.slot}] "
    if child.kind == "pipeline" and child.target_scope is not None:
        return edge + scope_label(
            graph, child.target_scope, "pipeline", show_module_types
        )
    if child.kind == "sram" and child.target_scope is not None:
        return edge + scope_label(graph, child.target_scope, "sram", show_module_types)
    if child.kind == "unresolved_pipeline":
        name = child.unresolved_name or child.slot
        return edge + f"[PIPE?] {name} (unresolved)"
    name = child.unresolved_name or child.slot
    return edge + f"[SRAM?] {name} (unresolved)"


def render_tree(
    graph: TreeGraph,
    ascii_tree: bool,
    show_module_types: bool,
) -> str:
    tee, elbow, pipe, space = (
        ("|-- ", "\\-- ", "|   ", "    ")
        if ascii_tree
        else ("├── ", "└── ", "│   ", "    ")
    )
    lines: list[str] = []

    def render_pipeline(scope_id: int, prefix: str, active: set[int]) -> None:
        if scope_id in active:
            lines.append(prefix + "[cycle]")
            return
        active = {*active, scope_id}
        entries = graph.pipeline_children.get(scope_id, [])
        for index, child in enumerate(entries):
            last = index == len(entries) - 1
            connector = elbow if last else tee
            lines.append(prefix + connector + child_label(graph, child, show_module_types))
            if child.kind == "pipeline" and child.target_scope is not None:
                render_pipeline(
                    child.target_scope,
                    prefix + (space if last else pipe),
                    active,
                )

    for root_index, root in enumerate(graph.roots):
        if root_index:
            lines.append("")
        lines.append(scope_label(graph, root, "pipeline", show_module_types))
        render_pipeline(root, "", set())
    return "\n".join(lines) + "\n"


def graph_to_json(graph: TreeGraph) -> dict[str, object]:
    def node(scope_id: int, active: set[int]) -> dict[str, object]:
        scope = graph.design.scopes[scope_id]
        if scope_id in active:
            return {
                "kind": "pipeline",
                "path": scope.path,
                "module": scope.module,
                "cycle": True,
                "children": [],
            }
        active = {*active, scope_id}
        result_children: list[dict[str, object]] = []
        for child in graph.pipeline_children.get(scope_id, []):
            if child.kind == "pipeline" and child.target_scope is not None:
                child_node = node(child.target_scope, active)
                child_node["slot"] = child.slot
                result_children.append(child_node)
            elif child.kind == "sram" and child.target_scope is not None:
                leaf = graph.design.scopes[child.target_scope]
                result_children.append(
                    {
                        "kind": "sram",
                        "slot": child.slot,
                        "path": leaf.path,
                        "module": leaf.module,
                    }
                )
            else:
                result_children.append(
                    {
                        "kind": child.kind,
                        "slot": child.slot,
                        "name": child.unresolved_name,
                    }
                )
        return {
            "kind": "pipeline",
            "path": scope.path,
            "module": scope.module,
            "children": result_children,
        }

    return {
        "roots": [node(root, set()) for root in graph.roots],
        "summary": {
            "pipelines": len(graph.pipeline_scopes),
            "srams": len(graph.sram_leaf_scopes),
            "unresolved": graph.unresolved_count,
        },
        "warnings": graph.warnings,
    }


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=(
            "Read generated Verilog/SystemVerilog and print the MBIST pipeline tree. "
            "Pipeline modules are intermediate nodes and SRAM macros are leaves."
        )
    )
    parser.add_argument(
        "rtl_dir", type=Path, help="generated RTL directory (or one RTL file)"
    )
    parser.add_argument(
        "--top",
        action="append",
        default=[],
        metavar="MODULE",
        help="top module; may be specified more than once (auto-detected by default)",
    )
    parser.add_argument(
        "--format",
        choices=("tree", "json"),
        default="tree",
        help="output format (default: tree)",
    )
    parser.add_argument("-o", "--output", type=Path, help="write output to this file")
    parser.add_argument("--ascii", action="store_true", help="use ASCII tree branches")
    parser.add_argument(
        "--no-module-types",
        action="store_true",
        help="hide module types in tree output",
    )
    parser.add_argument(
        "--sram-regex",
        default=DEFAULT_SRAM_REGEX,
        help=(
            "regex used to identify the SRAM macro below an MBIST SRAM endpoint "
            f"(default: {DEFAULT_SRAM_REGEX!r})"
        ),
    )
    parser.add_argument(
        "--max-instances",
        type=int,
        default=1_000_000,
        help="maximum elaborated hierarchy instances (default: 1000000)",
    )
    parser.add_argument("--quiet", action="store_true", help="suppress summary/warnings")
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    if args.max_instances <= 0:
        raise MbistTreeError("--max-instances must be greater than zero")
    try:
        sram_pattern = re.compile(args.sram_regex)
    except re.error as error:
        raise MbistTreeError(f"invalid --sram-regex: {error}") from error

    sources, filelist_order = discover_sources(args.rtl_dir)
    modules, warnings = load_modules(sources)
    tops, top_warnings = infer_tops(modules, args.top, filelist_order)
    warnings.extend(top_warnings)

    design = ElaboratedDesign(modules, args.max_instances)
    design.elaborate(tops)
    warnings.extend(design.warnings)
    graph = build_tree_graph(design, sram_pattern)
    warnings.extend(graph.warnings)
    graph.warnings = warnings

    if args.format == "json":
        output = json.dumps(graph_to_json(graph), indent=2, ensure_ascii=False) + "\n"
    else:
        output = render_tree(
            graph,
            ascii_tree=args.ascii,
            show_module_types=not args.no_module_types,
        )

    if args.output is not None:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(output, encoding="utf-8")
    else:
        sys.stdout.write(output)

    if not args.quiet:
        for warning in warnings:
            print(f"warning: {warning}", file=sys.stderr)
        print(
            "parsed "
            f"{len(sources)} files, {len(modules)} modules, {len(design.scopes)} instances; "
            f"tops={','.join(tops)}; pipelines={len(graph.pipeline_scopes)}, "
            f"srams={len(graph.sram_leaf_scopes)}, unresolved={graph.unresolved_count}",
            file=sys.stderr,
        )
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except MbistTreeError as error:
        print(f"error: {error}", file=sys.stderr)
        raise SystemExit(2)
