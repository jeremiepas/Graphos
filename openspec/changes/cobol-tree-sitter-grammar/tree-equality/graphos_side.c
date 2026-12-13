#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
typedef struct { const char *type, *field; uint32_t sb, eb, sr, sc, er, ec, child_count; uint8_t named, err, missing, r; } N;
N *graphos_cobol_parse(const char *, uint32_t, int, int, uint64_t, const size_t *, uint32_t *, uint32_t *);
void graphos_cobol_free(N *);
static uint32_t pos;
static N *nodes;
static void sexp(FILE *o) {
  N *n = &nodes[pos++];
  if (n->named) { if (n->field) fprintf(o, "%s: ", n->field); fprintf(o, n->missing ? "(MISSING %s" : "(%s", n->type); }
  for (uint32_t i = 0; i < n->child_count; i++) { if (nodes[pos].named) fputc(' ', o); sexp(o); }
  if (n->named) fputc(')', o);
}
int main(int argc, char **argv) {
  int fmt = strcmp(argv[1], "free") == 0;
  for (int a = 2; a < argc; a++) {
    FILE *f = fopen(argv[a], "rb"); fseek(f, 0, SEEK_END); long len = ftell(f); rewind(f);
    char *buf = malloc(len + 1); if (fread(buf, 1, len, f) != (size_t)len) return 1; fclose(f);
    uint32_t count, errors;
    nodes = graphos_cobol_parse(buf, len, fmt, 0 /* every visible node */, 0, NULL, &count, &errors);
    if (!nodes) { printf("%s FAILED\n", argv[a]); continue; }
    printf("%s nodes=%u errors=%u root=%s\n", argv[a], count, errors, nodes[0].type);
    if (getenv("SEXP")) { pos = 0; sexp(stdout); putchar('\n'); }
    graphos_cobol_free(nodes); free(buf);
  }
}
