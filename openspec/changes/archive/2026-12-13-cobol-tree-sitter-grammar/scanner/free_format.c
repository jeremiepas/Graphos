/* Graphos (cobol-language-support, design D2): a second language value for
 * COBOL free source format. It is a copy of the generated language whose
 * external scanner `scan` entry point is the free-format one of scanner.c;
 * the parse table is shared, so the binary holds one COBOL parser. */
#include <pthread.h>
#include <stdbool.h>
#include "tree_sitter/parser.h"

extern const TSLanguage *tree_sitter_COBOL(void);
bool tree_sitter_COBOL_free_external_scanner_scan(void *payload, TSLexer *lexer,
                                                 const bool *valid_symbols);

static TSLanguage free_language;
static pthread_once_t free_language_once = PTHREAD_ONCE_INIT;

static void init_free_language(void) {
    free_language = *tree_sitter_COBOL();
    free_language.external_scanner.scan = tree_sitter_COBOL_free_external_scanner_scan;
}

const TSLanguage *tree_sitter_COBOL_free(void) {
    pthread_once(&free_language_once, init_free_language);
    return &free_language;
}
