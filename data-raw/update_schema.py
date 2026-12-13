"""Write inst/schema/tpp.json from ehrQL's table definitions.

ehrQL defines each table as a Python class in ehrql/tables/tpp.py, some of
them building on classes in ehrql/tables/core.py. This script downloads those
two files from GitHub and reads them with Python's `ast` module, which turns
source code into a tree we can walk *without running it*. So ehrQL never has
to be installed.

Usage (from the package root):

    python3 data-raw/update_schema.py
    python3 data-raw/update_schema.py --ref v1.2.3 --out inst/schema/tpp.json

The schema is never edited by hand: rerun this script instead.
"""

import argparse
import ast
import datetime
import json
import os
import sys
import urllib.request

REPO = "opensafely-core/ehrql"
TPP_PATH = "ehrql/tables/tpp.py"
CORE_PATH = "ehrql/tables/core.py"


# ---------------------------------------------------------------------------
# Downloading
# ---------------------------------------------------------------------------


def fetch(url):
    """Return the body of `url` as text."""
    with urllib.request.urlopen(url) as response:
        return response.read().decode("utf-8")


def fetch_json(url):
    return json.loads(fetch(url))


def resolve_ref(ref):
    """Turn a branch, tag or SHA into the full SHA of that commit.

    We then download both files at that exact SHA, so they're guaranteed to
    come from the same commit even if someone pushes to ehrQL mid-download.
    """
    commit = fetch_json(f"https://api.github.com/repos/{REPO}/commits/{ref}")
    return commit["sha"]


def last_change(path, sha):
    """The most recent commit (on or before `sha`) that touched `path`."""
    url = (
        f"https://api.github.com/repos/{REPO}/commits"
        f"?path={path}&sha={sha}&per_page=1"
    )
    commit = fetch_json(url)[0]
    return {"sha": commit["sha"], "date": commit["commit"]["committer"]["date"]}


def fetch_source(path, sha):
    return fetch(f"https://raw.githubusercontent.com/{REPO}/{sha}/{path}")


# ---------------------------------------------------------------------------
# Turning small pieces of syntax into plain values
# ---------------------------------------------------------------------------


class SchemaError(Exception):
    """Raised when the source contains something this script doesn't handle.

    We fail loudly rather than guess, so a change in ehrQL can't silently
    produce a wrong schema.
    """


def evaluate(node, names):
    """Work out the value of a small expression without running any code.

    Handles only what ehrQL's table files actually use: literals, lists,
    module-level string variables, `datetime.date(y, m, d)` and `list("ABC")`.
    Dates become "YYYY-MM-DD" strings, because JSON has no date type.
    `names` maps module-level variable names to their values.
    """
    # 1, "abc", None, True, 32_800 ...
    if isinstance(node, ast.Constant):
        return node.value
    # [a, b, c] or (a, b, c)
    if isinstance(node, (ast.List, ast.Tuple)):
        return [evaluate(item, names) for item in node.elts]
    # a module-level variable, e.g. eca_diagnosis_description
    if isinstance(node, ast.Name) and node.id in names:
        return names[node.id]
    if isinstance(node, ast.Call):
        function = ast.unparse(node.func)
        args = [evaluate(arg, names) for arg in node.args]
        # datetime.date(2016, 4, 1) -> "2016-04-01"
        if function == "datetime.date":
            return datetime.date(*args).isoformat()
        # list("ABC") -> ["A", "B", "C"]
        if function == "list" and len(args) == 1:
            return list(args[0])
    raise SchemaError(
        f"line {node.lineno}: don't know how to evaluate `{ast.unparse(node)}`"
    )


# The column types ehrQL uses, mapped to the names we put in the JSON.
# Plain Python types get short names; code types keep ehrQL's class name.
COLUMN_TYPES = {
    "int": "int",
    "float": "float",
    "str": "str",
    "bool": "bool",
    "datetime.date": "date",
    "SNOMEDCTCode": "SNOMEDCTCode",
    "DMDCode": "DMDCode",
    "ICD10Code": "ICD10Code",
    "OPCS4Code": "OPCS4Code",
    "CTV3Code": "CTV3Code",
    "ICD10MultiCodeString": "ICD10MultiCodeString",
    "OPCS4MultiCodeString": "OPCS4MultiCodeString",
}

# For each constraint type, the names of its arguments in order. ehrQL
# defines these in ehrql/query_model/table_schema.py. We need them because
# the source sometimes passes arguments by position, e.g.
# `Constraint.ClosedRange(0, 999)`, and we want named fields in the JSON.
CONSTRAINT_ARGS = {
    "NotNull": [],
    "Unique": [],
    "FirstOfMonth": [],
    "Categorical": ["values"],
    "Regex": ["regex"],
    "ClosedRange": ["minimum", "maximum", "step"],
    "GeneralRange": ["minimum", "maximum", "includes_minimum", "includes_maximum"],
    "DateAfter": ["column_names"],
}


def parse_constraint(node, names):
    """`Constraint.ClosedRange(0, 999)` -> {"type": "ClosedRange", "minimum": 0, ...}"""
    function = ast.unparse(node.func)  # e.g. "Constraint.ClosedRange"
    kind = function.removeprefix("Constraint.")
    if not function.startswith("Constraint.") or kind not in CONSTRAINT_ARGS:
        raise SchemaError(f"line {node.lineno}: unknown constraint `{function}`")

    constraint = {"type": kind}
    arg_names = CONSTRAINT_ARGS[kind]
    if len(node.args) > len(arg_names):
        raise SchemaError(f"line {node.lineno}: too many arguments to {kind}")
    # Positional arguments take the names in CONSTRAINT_ARGS, in order ...
    for name, arg in zip(arg_names, node.args):
        constraint[name] = evaluate(arg, names)
    # ... and keyword arguments name themselves.
    for keyword in node.keywords:
        if keyword.arg not in arg_names:
            raise SchemaError(
                f"line {node.lineno}: unknown argument `{keyword.arg}` to {kind}"
            )
        constraint[keyword.arg] = evaluate(keyword.value, names)
    return constraint


# ---------------------------------------------------------------------------
# Reading tables
# ---------------------------------------------------------------------------


# Series arguments we deliberately leave out of the JSON. Any argument not
# handled in parse_column() and not listed here stops the script.
IGNORED_SERIES_ARGS = {
    # Notes for people building an ehrQL backend (core.py), not for users.
    "implementation_notes_to_add_to_description",
}


def parse_column(name, call, names):
    """One `name = Series(type, ...)` line -> a column dict."""
    type_name = ast.unparse(call.args[0])
    if type_name not in COLUMN_TYPES:
        raise SchemaError(f"line {call.lineno}: unknown column type `{type_name}`")

    column = {
        "name": name,
        "type": COLUMN_TYPES[type_name],
        "description": "",
        "constraints": [],
        "dummy_data_constraints": [],
    }
    for keyword in call.keywords:
        if keyword.arg == "description":
            column["description"] = evaluate(keyword.value, names)
        elif keyword.arg in ("constraints", "dummy_data_constraints"):
            column[keyword.arg] = [
                parse_constraint(item, names) for item in keyword.value.elts
            ]
        elif keyword.arg in IGNORED_SERIES_ARGS:
            pass
        else:
            raise SchemaError(
                f"line {call.lineno}: unknown Series argument `{keyword.arg}`"
            )
    return column


def is_series_call(node):
    return isinstance(node, ast.Call) and ast.unparse(node.func) == "Series"


def parse_tables(source, inherited=None):
    """Read every `@table` class in one file.

    Returns a dict of table name -> table dict. `inherited` holds tables
    already read from core.py, which a tpp.py table can build on.
    """
    inherited = inherited or {}
    tree = ast.parse(source)

    # Module-level `name = <value>` lines, e.g. a shared description string.
    # Only ones we can evaluate are kept; tables refer to nothing else.
    names = {}
    for node in tree.body:
        if isinstance(node, ast.Assign) and len(node.targets) == 1:
            target = node.targets[0]
            if isinstance(target, ast.Name):
                try:
                    names[target.id] = evaluate(node.value, names)
                except SchemaError:
                    pass

    tables = {}
    for node in tree.body:
        if not isinstance(node, ast.ClassDef):
            continue
        if "table" not in [ast.unparse(d) for d in node.decorator_list]:
            continue
        tables[node.name] = parse_table(node, names, inherited)
    return tables


def parse_table(node, names, inherited):
    """One `@table class name(Base): ...` -> a table dict."""
    if len(node.bases) != 1:
        raise SchemaError(f"line {node.lineno}: expected exactly one base class")
    base = ast.unparse(node.bases[0])

    # The base class is either a frame type, or (for tables extending core.py)
    # `ehrql.tables.core.<table>.__class__`, meaning "the class of core's table".
    if base in ("PatientFrame", "EventFrame"):
        frame = base
        columns = []
    elif base.startswith("ehrql.tables.core.") and base.endswith(".__class__"):
        parent_name = base.removeprefix("ehrql.tables.core.").removesuffix(
            ".__class__"
        )
        if parent_name not in inherited:
            raise SchemaError(f"line {node.lineno}: unknown core table `{parent_name}`")
        parent = inherited[parent_name]
        frame = parent["frame"]
        # Copy, so adding columns here doesn't change the core table.
        columns = [dict(column) for column in parent["columns"]]
    else:
        raise SchemaError(f"line {node.lineno}: unknown base class `{base}`")

    activation_filter_field = None
    for statement in node.body:
        # class _meta: activation_filter_field = ...
        if isinstance(statement, ast.ClassDef) and statement.name == "_meta":
            for meta in statement.body:
                if (
                    isinstance(meta, ast.Assign)
                    and ast.unparse(meta.targets[0]) == "activation_filter_field"
                ):
                    activation_filter_field = evaluate(meta.value, names)

        # column_name = Series(...)
        elif isinstance(statement, ast.Assign) and is_series_call(statement.value):
            name = ast.unparse(statement.targets[0])
            column = parse_column(name, statement.value, names)
            # A redefined column replaces the inherited one in place;
            # a new column goes on the end.
            existing = [c["name"] for c in columns]
            if name in existing:
                columns[existing.index(name)] = column
            else:
                columns.append(column)

    # Only a string names a date column. False and None both mean "this table
    # isn't filtered by registration".
    if not isinstance(activation_filter_field, str):
        activation_filter_field = None

    return {
        "frame": frame,
        "rows_per_patient": "one" if frame == "PatientFrame" else "many",
        "registration_date_column": activation_filter_field,
        "columns": columns,
    }


def table_names(source):
    """The names in tpp.py's `__all__`: the tables ehrQL exposes."""
    for node in ast.parse(source).body:
        if isinstance(node, ast.Assign) and ast.unparse(node.targets[0]) == "__all__":
            return evaluate(node.value, {})
    raise SchemaError("tpp.py has no __all__")


# ---------------------------------------------------------------------------
# Putting it together
# ---------------------------------------------------------------------------


def build_schema(ref):
    sha = resolve_ref(ref)
    core_source = fetch_source(CORE_PATH, sha)
    tpp_source = fetch_source(TPP_PATH, sha)

    core_tables = parse_tables(core_source)
    tpp_tables = parse_tables(tpp_source, inherited=core_tables)

    # tpp.py's __all__ lists every table, including ones it imports unchanged
    # from core.py (such as `patients`).
    tables = {}
    for name in table_names(tpp_source):
        if name in tpp_tables:
            table = tpp_tables[name]
        elif name in core_tables:
            table = core_tables[name]
        else:
            raise SchemaError(f"table `{name}` is in __all__ but not defined")
        del table["frame"]  # rows_per_patient says the same thing
        tables[name] = table

    return {
        "source": {
            "repository": REPO,
            "ref": ref,
            "commit": sha,
            "files": {
                TPP_PATH: last_change(TPP_PATH, sha),
                CORE_PATH: last_change(CORE_PATH, sha),
            },
            "retrieved": datetime.date.today().isoformat(),
        },
        "tables": tables,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--ref", default="main", help="ehrQL branch, tag or SHA")
    parser.add_argument("--out", default="inst/schema/tpp.json", help="output file")
    args = parser.parse_args()

    try:
        schema = build_schema(args.ref)
    except SchemaError as error:
        sys.exit(f"update_schema.py: {error}")

    # Create the output folder (e.g. inst/schema/) if it doesn't exist yet.
    os.makedirs(os.path.dirname(args.out) or ".", exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as file:
        json.dump(schema, file, indent=2, ensure_ascii=False)
        file.write("\n")

    n_columns = sum(len(t["columns"]) for t in schema["tables"].values())
    print(
        f"Wrote {len(schema['tables'])} tables ({n_columns} columns) "
        f"from {REPO}@{schema['source']['commit'][:7]} to {args.out}"
    )


if __name__ == "__main__":
    main()
