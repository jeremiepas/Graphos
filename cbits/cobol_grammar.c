/*
 * COBOL parsing for Graphos.Infrastructure.Extract.TreeSitter.CobolGrammar
 * (cobol-tree-sitter-grammar, design D1 route 3).
 *
 * The COBOL grammar (vendor/tree-sitter-cobol, upstream 550020d) is ABI 14;
 * the tree-sitter runtime of the Haskell `tree-sitter` package reads ABI 9-11
 * only, and the grammar cannot be rewritten to ABI 11 (its 558 production ids
 * do not fit the 8-bit production id of an ABI-11 parse action; see
 * openspec/changes/cobol-tree-sitter-grammar/README.md). This translation unit
 * therefore compiles a second runtime, tree-sitter v0.24.7
 * (vendor/tree-sitter-abi14), as one unity build whose every global symbol is
 * renamed graphos_ts14_* by ts_abi14_prefix.h, and exposes one function that
 * parses a file and returns its tree as a flat pre-order array. No tree-sitter
 * value crosses into Haskell, so the two runtimes never see each other's
 * structures.
 */
/* lib.c sets this first; it must precede every system header of the unit. */
#define _POSIX_C_SOURCE 200112L
#include "ts_abi14_prefix.h"

/* The runtime sources include "tree_sitter/api.h"; the include path of this
 * package also holds the ABI-11 api.h of the Haskell runtime, under the same
 * include guard. Including the ABI-14 header first by its relative path makes
 * every later include of that name a no-op, and the check below fails the
 * build if the wrong header ever wins. */
#include "../vendor/tree-sitter-abi14/lib/include/tree_sitter/api.h"
#if TREE_SITTER_LANGUAGE_VERSION != 14
#error "cobol_grammar.c: expected the ABI-14 tree-sitter api.h"
#endif

#include "../vendor/tree-sitter-abi14/lib/src/lib.c"

#include <stdint.h>
#include <stdlib.h>

const TSLanguage *tree_sitter_COBOL(void);
const TSLanguage *tree_sitter_COBOL_free(void);

/* One node of the tree, in pre-order; its `child_count` children follow it.
 * `type` and `field` point into the grammar's static tables. */
typedef struct {
  const char *type;
  const char *field;
  uint32_t start_byte;
  uint32_t end_byte;
  uint32_t start_row;
  uint32_t start_column;
  uint32_t end_row;
  uint32_t end_column;
  uint32_t child_count;
  uint8_t is_named;
  uint8_t is_error;
  uint8_t is_missing;
  uint8_t reserved;
} GraphosCobolNode;

/* The Haskell side (CobolGrammar.readRaw) reads these offsets. */
#include <stddef.h>
_Static_assert(sizeof(GraphosCobolNode) == 48, "GraphosCobolNode is 48 bytes");
_Static_assert(offsetof(GraphosCobolNode, start_byte) == 16, "start_byte at 16");
_Static_assert(offsetof(GraphosCobolNode, child_count) == 40, "child_count at 40");
_Static_assert(offsetof(GraphosCobolNode, is_named) == 44, "is_named at 44");

/* The same depth bound as the Haskell walk of the other grammars
 * (TreeSitter.Core.maxDepth): nodes deeper than this are left out. */
#define GRAPHOS_COBOL_MAX_DEPTH 256

typedef struct {
  GraphosCobolNode *nodes;
  uint32_t count;
  uint32_t capacity;
  int failed;
} NodeBuffer;

static uint32_t push_node(NodeBuffer *buf) {
  if (buf->count == buf->capacity) {
    uint32_t capacity = buf->capacity ? buf->capacity * 2 : 1024;
    GraphosCobolNode *grown = realloc(buf->nodes, capacity * sizeof(GraphosCobolNode));
    if (grown == NULL) {
      buf->failed = 1;
      return UINT32_MAX;
    }
    buf->nodes = grown;
    buf->capacity = capacity;
  }
  return buf->count++;
}

static void record(NodeBuffer *buf, TSTreeCursor *cursor, unsigned depth) {
  uint32_t index = push_node(buf);
  if (index == UINT32_MAX) return;
  TSNode node = ts_tree_cursor_current_node(cursor);
  TSPoint start = ts_node_start_point(node);
  TSPoint end = ts_node_end_point(node);
  GraphosCobolNode *out = &buf->nodes[index];
  out->type = ts_node_type(node);
  out->field = ts_tree_cursor_current_field_name(cursor);
  out->start_byte = ts_node_start_byte(node);
  out->end_byte = ts_node_end_byte(node);
  out->start_row = start.row;
  out->start_column = start.column;
  out->end_row = end.row;
  out->end_column = end.column;
  out->child_count = 0;
  out->is_named = ts_node_is_named(node);
  out->is_error = ts_node_is_error(node);
  out->is_missing = ts_node_is_missing(node);
  out->reserved = 0;
  if (depth >= GRAPHOS_COBOL_MAX_DEPTH) return;
  uint32_t children = 0;
  if (ts_tree_cursor_goto_first_child(cursor)) {
    do {
      record(buf, cursor, depth + 1);
      if (buf->failed) return;
      children++;
    } while (ts_tree_cursor_goto_next_sibling(cursor));
    ts_tree_cursor_goto_parent(cursor);
  }
  buf->nodes[index].child_count = children;
}

/* Error regions: ERROR nodes that are not inside another ERROR node, and
 * MISSING nodes. Counted over the whole tree, not only the recorded part. */
static uint32_t error_regions(TSTreeCursor *cursor, int inside_error) {
  TSNode node = ts_tree_cursor_current_node(cursor);
  if (ts_node_is_missing(node)) return 1;
  int is_error = ts_node_is_error(node);
  uint32_t n = (is_error && !inside_error) ? 1 : 0;
  if (!ts_node_has_error(node)) return n;
  if (ts_tree_cursor_goto_first_child(cursor)) {
    do {
      n += error_regions(cursor, inside_error || is_error);
    } while (ts_tree_cursor_goto_next_sibling(cursor));
    ts_tree_cursor_goto_parent(cursor);
  }
  return n;
}

/* Parse `length` bytes of COBOL source in fixed (free_format == 0) or free
 * source format. Returns the nodes in pre-order (the root first) and sets
 * `*count` and `*errors`, or returns NULL when the parse fails or runs past
 * `timeout_micros` (0: no limit). Free the result with graphos_cobol_free. */
GraphosCobolNode *graphos_cobol_parse(const char *source, uint32_t length, int free_format,
                                      uint64_t timeout_micros, uint32_t *count,
                                      uint32_t *errors) {
  *count = 0;
  *errors = 0;
  TSParser *parser = ts_parser_new();
  if (parser == NULL) return NULL;
  if (!ts_parser_set_language(parser, free_format ? tree_sitter_COBOL_free() : tree_sitter_COBOL())) {
    ts_parser_delete(parser);
    return NULL;
  }
  ts_parser_set_timeout_micros(parser, timeout_micros);
  TSTree *tree = ts_parser_parse_string(parser, NULL, source, length);
  ts_parser_delete(parser);
  if (tree == NULL) return NULL;

  TSNode root = ts_tree_root_node(tree);
  NodeBuffer buf = {NULL, 0, 0, 0};
  TSTreeCursor cursor = ts_tree_cursor_new(root);
  record(&buf, &cursor, 0);
  ts_tree_cursor_reset(&cursor, root);
  uint32_t regions = error_regions(&cursor, 0);
  ts_tree_cursor_delete(&cursor);
  ts_tree_delete(tree);
  if (buf.failed) {
    free(buf.nodes);
    return NULL;
  }
  *count = buf.count;
  *errors = regions;
  return buf.nodes;
}

void graphos_cobol_free(GraphosCobolNode *nodes) {
  free(nodes);
}
