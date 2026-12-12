"""Graphos command extractor for Python: one Module node per file, its top-level classes and functions,
and one `imports` edge per import that resolves to a file of the repository.

    python3 -I py_imports.py [--roots DIR,DIR] FILE     (run from the repository root; FILE is relative to it)

Graphos v0.3.1 has no import resolver for Python, so its Bunch clustering sees no dependency between
Python files. This extractor gives it the file dependency graph. The file is parsed, never run.
Roots are the directories that hold top-level packages; `langgraph` is a namespace package spread
over several of them, so every root is tried.
"""
import ast
import json
import os
import sys

ROOTS = [
    "libs/langgraph", "libs/checkpoint", "libs/checkpoint-sqlite", "libs/checkpoint-postgres",
    "libs/checkpoint-conformance", "libs/prebuilt", "libs/sdk-py", "libs/cli",
]


def module_file(parts):
    """The file of a dotted module name, or None when it is not in the repository."""
    for root in ROOTS:
        base = os.path.join(root, *parts)
        if os.path.isfile(base + ".py"):
            return base + ".py"
        if os.path.isfile(os.path.join(base, "__init__.py")):
            return os.path.join(base, "__init__.py")
    return None


def package_parts(path):
    """The dotted package a file lives in, as a list of names, or None outside every root."""
    norm = os.path.normpath(path)
    for root in sorted(ROOTS, key=len, reverse=True):
        prefix = os.path.normpath(root) + os.sep
        if norm.startswith(prefix):
            return norm[len(prefix):].split(os.sep)[:-1]
    return None


def targets(tree, path):
    found = []
    here = package_parts(path)
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            for alias in node.names:
                parts = alias.name.split(".")
                while parts:
                    target = module_file(parts)
                    if target:
                        found.append((target, node.lineno))
                        break
                    parts = parts[:-1]
        elif isinstance(node, ast.ImportFrom):
            if node.level:
                if here is None:
                    continue
                base = here[: len(here) - (node.level - 1)] if node.level > 1 else list(here)
            else:
                base = []
            base = base + (node.module.split(".") if node.module else [])
            for alias in node.names:
                target = module_file(base + [alias.name]) or (module_file(base) if base else None)
                if target:
                    found.append((target, node.lineno))
    return found


def main():
    global ROOTS
    args = sys.argv[1:]
    if args and args[0] == "--roots":
        ROOTS = args[1].split(",")
        args = args[2:]
    path = os.path.normpath(args[0])
    with open(path, encoding="utf-8", errors="replace") as handle:
        source = handle.read()
    lines = source.count("\n") + 1
    name = os.path.basename(path)
    nodes = [{"id": "Module:" + name, "label": name, "kind": "Module", "file_type": "code",
              "line_start": 1, "line_end": lines}]
    edges = []
    try:
        tree = ast.parse(source)
    except SyntaxError:
        print(json.dumps({"nodes": nodes, "edges": edges}))
        return
    for item in tree.body:
        if isinstance(item, (ast.ClassDef, ast.FunctionDef, ast.AsyncFunctionDef)):
            kind = "Class" if isinstance(item, ast.ClassDef) else "Function"
            node_id = kind + ":" + item.name
            nodes.append({"id": node_id, "label": item.name, "kind": kind, "file_type": "code",
                          "line_start": item.lineno, "line_end": getattr(item, "end_lineno", item.lineno)})
            edges.append({"source": "Module:" + name, "target": node_id, "relation": "contains"})
    seen = set()
    for target, _line in targets(tree, path):
        if target == path or target in seen:
            continue
        seen.add(target)
        node_id = "External:" + target
        nodes.append({"id": node_id, "label": target, "kind": "External", "file_type": "code",
                      "source_file": target})
        edges.append({"source": "Module:" + name, "target": node_id, "relation": "imports"})
    print(json.dumps({"nodes": nodes, "edges": edges}))


main()
