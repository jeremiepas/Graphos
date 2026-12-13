#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <tree_sitter/api.h>
const TSLanguage *tree_sitter_COBOL(void);
const TSLanguage *tree_sitter_COBOL_free(void);
int main(int argc, char **argv) {
  int fmt = strcmp(argv[1], "free") == 0;
  TSParser *p = ts_parser_new();
  ts_parser_set_language(p, fmt ? tree_sitter_COBOL_free() : tree_sitter_COBOL());
  for (int a = 2; a < argc; a++) {
    FILE *f = fopen(argv[a], "rb"); fseek(f, 0, SEEK_END); long len = ftell(f); rewind(f);
    char *buf = malloc(len + 1); if (fread(buf, 1, len, f) != (size_t)len) return 1; fclose(f);
    TSTree *t = ts_parser_parse_string(p, NULL, buf, len);
    char *s = ts_node_string(ts_tree_root_node(t));
    printf("%s\n%s\n", argv[a], s);
    free(s); ts_tree_delete(t); free(buf);
  }
}
