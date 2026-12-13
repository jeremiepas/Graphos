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

/* Which api.h the runtime sources see. They include "tree_sitter/api.h", and
 * the C include path of this package also holds the ABI-11 api.h of the
 * Haskell tree-sitter package, which uses the same include guard
 * (TREE_SITTER_API_H_). The ABI-14 header is included first, by a path
 * relative to this file, so it defines the guard and every later
 * "tree_sitter/api.h" include is skipped whichever file the search would
 * find. The #error below fails the build if the ABI-11 header was read
 * instead (its TREE_SITTER_LANGUAGE_VERSION is 11). */
#include "../vendor/tree-sitter-abi14/lib/include/tree_sitter/api.h"
#if TREE_SITTER_LANGUAGE_VERSION != 14
#error "cobol_grammar.c: expected the ABI-14 tree-sitter api.h"
#endif

#include "../vendor/tree-sitter-abi14/lib/src/lib.c"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif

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

/* What graphos_cobol_parse returns. */
#define GRAPHOS_COBOL_ALL_NODES 0      /* every visible node */
#define GRAPHOS_COBOL_NAMED_NODES 1    /* named nodes only */
#define GRAPHOS_COBOL_EXTRACTOR_NODES 2 /* the root, ERROR nodes and the kinds
                                          Extract.Cobol.treeDefinitions reads;
                                          a left-out node's kept descendants
                                          become children of its nearest kept
                                          ancestor */

typedef struct {
  GraphosCobolNode *nodes;
  uint32_t count;
  uint32_t capacity;
  int failed;
  int mode;
  TSSymbol kept[6];
  const size_t *cancel; /* set by another thread: stop and free */
} NodeBuffer;

static int cancelled(const size_t *cancel) {
  return cancel != NULL && __atomic_load_n(cancel, __ATOMIC_RELAXED) != 0;
}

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

static int keeps(const NodeBuffer *buf, TSNode node) {
  switch (buf->mode) {
    case GRAPHOS_COBOL_ALL_NODES: return 1;
    case GRAPHOS_COBOL_NAMED_NODES: return ts_node_is_named(node);
    default: {
      if (ts_node_is_error(node)) return 1;
      TSSymbol sym = ts_node_symbol(node);
      for (size_t i = 0; i < sizeof(buf->kept) / sizeof(buf->kept[0]); i++)
        if (buf->kept[i] != 0 && sym == buf->kept[i]) return 1;
      return 0;
    }
  }
}

/* Record the cursor's node (when kept, or when it is the root) and its
 * descendants. Returns the number of nodes appended as direct children of the
 * caller's node: 1 for a kept node, or the kept children a left-out node
 * passes up. */
static uint32_t record(NodeBuffer *buf, TSTreeCursor *cursor, unsigned depth, int is_root) {
  TSNode node = ts_tree_cursor_current_node(cursor);
  int kept = is_root || keeps(buf, node);
  uint32_t index = UINT32_MAX;
  if (kept) {
    index = push_node(buf);
    if (index == UINT32_MAX) return 0;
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
  }
  uint32_t children = 0;
  if (depth < GRAPHOS_COBOL_MAX_DEPTH && ts_tree_cursor_goto_first_child(cursor)) {
    do {
      /* an anonymous node has no children, so leaving it out loses nothing */
      if (buf->mode != GRAPHOS_COBOL_ALL_NODES && !ts_node_is_named(ts_tree_cursor_current_node(cursor))) continue;
      if (cancelled(buf->cancel)) {
        buf->failed = 1;
        return 0;
      }
      children += record(buf, cursor, depth + 1, 0);
      if (buf->failed) return 0;
    } while (ts_tree_cursor_goto_next_sibling(cursor));
    ts_tree_cursor_goto_parent(cursor);
  }
  if (!kept) return children;
  buf->nodes[index].child_count = children;
  return 1;
}

/* Error regions: ERROR nodes that are not inside another ERROR node, and
 * MISSING nodes outside ERROR nodes. Counted over the whole tree, not only
 * the recorded part, with an explicit walk (no recursion, so no depth bound
 * is needed). */
static uint32_t error_regions(TSNode root) {
  uint32_t n = 0;
  uint32_t error_depth = 0; /* number of ERROR ancestors of the cursor's node, itself included */
  TSTreeCursor cursor = ts_tree_cursor_new(root);
  for (;;) {
    TSNode node = ts_tree_cursor_current_node(&cursor);
    int is_error = ts_node_is_error(node);
    if (is_error) {
      if (error_depth == 0) n++;
      error_depth++;
    } else if (error_depth == 0 && ts_node_is_missing(node)) {
      n++;
    }
    /* descend only where an error can be */
    if ((ts_node_has_error(node) || is_error) && ts_tree_cursor_goto_first_child(&cursor)) continue;
    if (is_error) error_depth--;
    /* climb until a next sibling exists */
    for (;;) {
      if (ts_tree_cursor_goto_next_sibling(&cursor)) break;
      if (!ts_tree_cursor_goto_parent(&cursor)) {
        ts_tree_cursor_delete(&cursor);
        return n;
      }
      if (ts_node_is_error(ts_tree_cursor_current_node(&cursor))) error_depth--;
    }
  }
}

/* Parse `length` bytes of COBOL source in fixed (free_format == 0) or free
 * source format. `mode` is one of the GRAPHOS_COBOL_*_NODES above; the
 * Haskell extractor asks for GRAPHOS_COBOL_EXTRACTOR_NODES, which keeps its
 * tree small. Returns the nodes in pre-order (the root first) and sets
 * `*count` and `*errors`, or returns NULL when the parse fails, runs past
 * `timeout_micros` (0: no limit) or sees `*cancel` non-zero (`cancel` may be
 * NULL). The flag is read between parse steps and between the nodes of the
 * walk; whatever the outcome, everything built here is freed before the
 * function returns, except the result. Free the result with
 * graphos_cobol_free. */
GraphosCobolNode *graphos_cobol_parse(const char *source, uint32_t length, int free_format,
                                      int mode, uint64_t timeout_micros, const size_t *cancel,
                                      uint32_t *count, uint32_t *errors) {
  *count = 0;
  *errors = 0;
  TSParser *parser = ts_parser_new();
  if (parser == NULL) return NULL;
  if (!ts_parser_set_language(parser, free_format ? tree_sitter_COBOL_free() : tree_sitter_COBOL())) {
    ts_parser_delete(parser);
    return NULL;
  }
  ts_parser_set_timeout_micros(parser, timeout_micros);
  ts_parser_set_cancellation_flag(parser, cancel);
  TSTree *tree = cancelled(cancel) ? NULL : ts_parser_parse_string(parser, NULL, source, length);
  ts_parser_delete(parser);
  if (tree == NULL) return NULL;

  TSNode root = ts_tree_root_node(tree);
  const TSLanguage *language = ts_tree_language(tree);
  NodeBuffer buf = {NULL, 0, 0, 0, mode, {0}, cancel};
  const char *kept[] = {"program_definition", "identification_division", "program_name", "procedure_division",
                        "section_header", "paragraph_header"};
  for (size_t i = 0; i < sizeof(kept) / sizeof(kept[0]); i++)
    buf.kept[i] = ts_language_symbol_for_name(language, kept[i], (uint32_t)strlen(kept[i]), true);
  TSTreeCursor cursor = ts_tree_cursor_new(root);
  record(&buf, &cursor, 0, 1);
  ts_tree_cursor_delete(&cursor);
  uint32_t regions = error_regions(root);
  ts_tree_delete(tree);
#ifdef __GLIBC__
  /* The tree is many small allocations (about 240 MB for an 80,000-line
   * file); hand the freed pages back so they do not add to the GHC heap's
   * peak. */
  malloc_trim(0);
#endif
  if (buf.failed || cancelled(cancel)) {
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
