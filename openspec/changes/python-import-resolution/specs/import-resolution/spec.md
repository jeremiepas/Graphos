## ADDED Requirements

### Requirement: Python import sites

Tree-sitter extraction (PRD §3.2 extract stage) SHALL read every `import_statement` and
`import_from_statement` of a Python file into an import site, wherever the statement stands in the
file: at module level, in a function or class body, in a `try` block and under
`if TYPE_CHECKING:`. A site SHALL carry the dotted module name (empty for `from . import x`), the
number of leading dots, the imported names without their aliases, whether the import is a star
import, and its 1-based line. A string that merely contains the word `import` SHALL yield no site.

#### Scenario: Plain and aliased imports

- **WHEN** a file contains `import os`, `import a.b.c as abc` and `from a.b import c as d, e`
- **THEN** three sites are read: module `os` with no name, module `a.b.c` with no name, and module
  `a.b` with the names `c` and `e`

#### Scenario: Relative imports keep their level

- **WHEN** a file contains `from . import x`, `from .. import y` and `from ..pkg.mod import z`
- **THEN** the sites have levels 1, 2 and 2, modules empty, empty and `pkg.mod`, and names `x`, `y`
  and `z`

#### Scenario: Imports inside a function and under TYPE_CHECKING

- **WHEN** a file imports `a.b` at module level, `c.d` inside a function body and `e.f` under
  `if TYPE_CHECKING:`
- **THEN** three sites are read, one for each

#### Scenario: A docstring that mentions an import

- **WHEN** a docstring contains the text `from langgraph.graph import StateGraph`
- **THEN** no site is read for it

### Requirement: Python source roots

The resolver SHALL resolve Python modules against an ordered list of source roots, each a directory
under which top-level packages live. When `resolve` holds an entry for `.py` of kind `package`, its
`roots` SHALL be the list, in the order written, and nothing SHALL be discovered. Otherwise the
list SHALL be discovered from the files of the corpus, in this order: every directory that holds a
`pyproject.toml`, a `setup.py` or a `setup.cfg`, and its `src` child directory when that exists;
then, for every Python file, the parent of the topmost directory of its unbroken chain of
directories that hold an `__init__.py`, unless that parent is a namespace package of a root of the
first kind (a directory reached from that root through directories named like Python identifiers
only). For one importing file, discovered roots SHALL be tried nearest first: a root that is an
ancestor of the file before the others, deeper ancestors first, the rest in ascending path order.
When the directory of the importing file is no package (it holds no `__init__.py` and no root
reaches it as a namespace package), that directory SHALL be tried first, for that file only, as
the first entry of `sys.path` of a script. The first root that holds the module SHALL win.

#### Scenario: A project file marks a root

- **WHEN** `libs/checkpoint/pyproject.toml` exists and `libs/checkpoint/langgraph/checkpoint/base/__init__.py`
  is extracted
- **THEN** `libs/checkpoint` is a source root

#### Scenario: A src layout

- **WHEN** `pyproject.toml` and `src/app/__init__.py` exist at the root of the corpus
- **THEN** both the corpus root and `src` are source roots, and `import app` resolves to
  `src/app/__init__.py`

#### Scenario: A package chain with no project file

- **WHEN** `tools/pkg/__init__.py` and `tools/pkg/sub/mod.py` exist, `tools/pkg/sub/__init__.py`
  exists, and no project file exists
- **THEN** `tools` is a source root

#### Scenario: A namespace package inside a project root adds no root

- **WHEN** `libs/langgraph/pyproject.toml` and `libs/langgraph/langgraph/pregel/__init__.py` exist,
  `libs/langgraph/langgraph` holds no `__init__.py`, and `libs/langgraph/langgraph/types.py` exists
- **THEN** `libs/langgraph/langgraph` is not a source root, and `import types` in
  `libs/langgraph/langgraph/pregel/_algo.py` resolves to `external:types`

#### Scenario: A directory of scripts

- **WHEN** `one.py` and `two.py` are the only files of a directory with no project file and no
  `__init__.py`, and `two.py` contains `from one import b`
- **THEN** the graph holds an `imports` edge from `two.py` to `one.py`

#### Scenario: Configured roots replace discovery

- **WHEN** the configuration holds `resolve: { ".py": { kind: package, roots: ["libs/core"] } }`
- **THEN** `libs/core` is the only source root, whatever project files the corpus holds

### Requirement: Python absolute import resolution

An absolute import (no leading dot) SHALL resolve, under the first source root that holds it, to
the file `a/b/c.py` or, when that is a directory with an `__init__.py`, to `a/b/c/__init__.py`.
`import a.b.c` SHALL resolve to the file of `a.b.c`, or to the file of the longest prefix of the
dotted name that a root holds when `a.b.c` itself is not a file of the repository. For
`from a.b import c`, each imported name SHALL resolve to the file of the submodule `a.b.c` when one
exists, and to the file of `a.b` otherwise. A star import SHALL resolve to the file of the module.
The target of the `imports` edge SHALL be the module node of the resolved file, the same node the
extraction of that file emits (`extraction-quality`, node identity derived from path), so that no
placeholder survives the build.

#### Scenario: A module file

- **WHEN** `libs/langgraph` is a source root, `libs/langgraph/langgraph/pregel/_algo.py` contains
  `from langgraph.channels.base import BaseChannel` and `libs/langgraph/langgraph/channels/base.py`
  is extracted
- **THEN** the graph holds an `imports` edge from the module node of `_algo.py` to the module node
  of `channels/base.py`

#### Scenario: A package resolves to its __init__

- **WHEN** a file contains `import langgraph.pregel` and `libs/langgraph/langgraph/pregel/__init__.py`
  is extracted
- **THEN** the edge target is the module node of `langgraph/pregel/__init__.py`

#### Scenario: A name that is a submodule

- **WHEN** a file contains `from langgraph.channels import base, topic`, and `base.py` and
  `topic.py` exist in `langgraph/channels/`
- **THEN** the file has one `imports` edge to `channels/base.py` and one to `channels/topic.py`, and
  none to `channels/__init__.py`

#### Scenario: A name that is defined in the package

- **WHEN** a file contains `from langgraph.channels import LastValue` and no file
  `langgraph/channels/LastValue.py` exists
- **THEN** the file has one `imports` edge to `langgraph/channels/__init__.py`

#### Scenario: Several sites, one edge

- **WHEN** a file imports from `langgraph.types` at module level and again inside two functions
- **THEN** the graph holds exactly one `imports` edge from that file to `langgraph/types.py`, and its
  metadata says three sites

### Requirement: Python relative import resolution

A relative import SHALL resolve against the package of the importing file: one leading dot is the
directory of the file, each further dot one directory up. The dotted module, when present, is
resolved below that directory, and the imported names are resolved as for an absolute import. A
relative import that climbs above every source root SHALL NOT resolve: it is counted as unresolved
and no edge and no node is created for it.

#### Scenario: A sibling module

- **WHEN** `pkg/a.py` contains `from . import b` and `pkg/b.py` is extracted
- **THEN** the graph holds an `imports` edge from `pkg/a.py` to `pkg/b.py`

#### Scenario: A module of the parent package

- **WHEN** `pkg/sub/a.py` contains `from ..util import helper` and `pkg/util.py` is extracted
- **THEN** the graph holds an `imports` edge from `pkg/sub/a.py` to `pkg/util.py`

#### Scenario: A name of the package itself

- **WHEN** `pkg/a.py` contains `from . import VERSION` and no `pkg/VERSION.py` exists
- **THEN** the edge target is `pkg/__init__.py`

#### Scenario: Above the top

- **WHEN** `pkg/a.py`, whose source root is the parent of `pkg`, contains `from ... import x`
- **THEN** no edge and no node is created, and the build counts one unresolved import

### Requirement: Python namespace packages across roots

A top-level package MAY be spread over several source roots with no `__init__.py` at its top. The
resolver SHALL try every source root for every module, so that a module resolves to the root that
holds its file, whichever root holds the importing file.

#### Scenario: One package name, two distributions

- **WHEN** `libs/langgraph` and `libs/checkpoint` are source roots,
  `libs/langgraph/langgraph/pregel/_algo.py` contains
  `from langgraph.checkpoint.base import Checkpoint`, and the only file for that module is
  `libs/checkpoint/langgraph/checkpoint/base/__init__.py`
- **THEN** the graph holds an `imports` edge from `_algo.py` to that `__init__.py`

### Requirement: Python external modules

An absolute import whose first name no source root holds SHALL resolve to one external module node
per first name (`external:<name>`), shared by every importing file, as for the other languages. An
absolute import whose first name a root holds but whose dotted name no root holds, not even by a
prefix, SHALL be counted as unresolved and SHALL create nothing.

A root holds a first name when a Python file of the corpus lies below it under that name: a module
file `<name>.py` or a package directory `<name>/`; a directory with no Python file holds nothing. A
root of the importing file's own project (an ancestor of the file, a configured root, or the
directory of a script) offers its module files and its packages; any other root offers its
packages only. A first name of the Python standard library SHALL resolve to `external:<name>`
unless the directory of the importing script holds it or a root of the importing file's own project
holds a package of that name; a root of another project never shadows it.

#### Scenario: An own-project package named like the standard library

- **WHEN** `proj/manage.py`, `proj/calendar/__init__.py`, `proj/calendar/models.py` and
  `proj/events/__init__.py` exist, and `proj/events/views.py` contains `from calendar.models import Event`
- **THEN** the edge goes to `proj/calendar/models.py`, not to `external:calendar`

#### Scenario: A sibling project's module

- **WHEN** `a/pyproject.toml` and `b/pyproject.toml` exist, `a/app/x.py` contains `import logging`
  and `import utils`, and `b/logging.py` and `b/utils.py` exist
- **THEN** the targets are `external:logging` and `external:utils`, and no edge goes to `b/`

#### Scenario: A data directory named like a module

- **WHEN** a root holds the directories `json/` and `html/` with no Python file, and a file of the
  corpus contains `import json` and `import html`
- **THEN** the targets are `external:json` and `external:html`, and nothing is counted as unresolved

#### Scenario: A standard library module and a package

- **WHEN** twelve files contain `import os.path` and five contain `from pydantic.fields import Field`
- **THEN** the graph holds exactly one node `external:os` and one node `external:pydantic`, with
  twelve and five incoming `imports` edges

#### Scenario: External modules add no file pair

- **WHEN** the graph of the previous scenario is folded to the file-level module dependency graph of
  `bunch-clustering`
- **THEN** the imports of `os` and `pydantic` add no pair of files

### Requirement: Python participates in cross-file connectivity

The Python tree-sitter path SHALL conform to the requirement "Cross-file connectivity": every
`Import` node it emits SHALL have an `imports` edge from the module node of its file, to a module
node of the repository or to an external module node, unless the import was counted as unresolved,
in which case no `Import` node SHALL be left without one. The build SHALL report, with the existing
resolution statistics, how many Python imports resolved to a repository file, how many to an
external module and how many were unresolved.

#### Scenario: Repository-scale connectivity (Python)

- **WHEN** the full pipeline runs on a Python repository of at least 100 source files spread over
  several distributions that share a namespace package (for example the `libs` directory of
  LangGraph at commit `3e3dbd4`, tests left out: 260 files)
- **THEN** `graph.json` holds `imports` edges whose source and target have different `source_file`
  values, the number of connected components is strictly less than the number of source files, and
  the file-level module dependency graph has at least one pair of files

#### Scenario: The counts add up

- **WHEN** a build reads 40 Python import sites, of which 25 resolve to repository files, 12 to
  external modules and 3 are unresolved
- **THEN** the build output names those three numbers for Python

### Requirement: Cached Python extractions are refreshed

An extraction of a Python file cached by a build that had no Python import resolution SHALL NOT be
reused: the cache fingerprint of the Python extraction path SHALL differ from the one of such a
build, so the file is extracted again and its `imports` edges exist after an incremental update.

#### Scenario: Incremental update over an old cache

- **WHEN** a corpus was built by a version without Python import resolution and is built again with
  `--update` by a version that has it, with no file changed
- **THEN** the second graph holds the Python `imports` edges
