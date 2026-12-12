# Free-format scanner for tree-sitter-cobol

Kept from `cobol-language-support` (gate 1.3) for task 1.1 of this change.

- `scanner.c`: upstream `yutaro-sakamoto/tree-sitter-cobol` `550020d` external scanner, patched
  with a second entry point `tree_sitter_COBOL_free_external_scanner_scan` for free format (no
  sequence area, no indicator column, no right margin, `*>` comments).
- `free_format.c`: `tree_sitter_COBOL_free()`, a copy of the generated language whose
  `external_scanner.scan` points to the free entry point (`pthread_once`).
- `LICENSE`: upstream MIT licence.
