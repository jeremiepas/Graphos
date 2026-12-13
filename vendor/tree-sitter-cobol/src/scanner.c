#include "tree_sitter/parser.h"
#include <stdbool.h>
#include <wctype.h>

enum TokenType {
    WHITE_SPACES,
    LINE_PREFIX_COMMENT,
    LINE_SUFFIX_COMMENT,
    LINE_COMMENT,
    COMMENT_ENTRY,
    multiline_string,
};

void *tree_sitter_COBOL_external_scanner_create() {
    return NULL;
}

static bool is_white_space(int c) {
    return iswspace(c) || c == ';' || c == ',';
}

static const int number_of_comment_entry_keywords = 9;
static char* any_content_keyword[] = {
    "author",
    "installlation",
    "date-written",
    "date-compiled",
    "security",
    "identification division",
    "environment division",
    "data division",
    "procedure division",
};

static bool start_with_word( TSLexer *lexer, char *words[], int number_of_words, int margin) {
    while(lexer->lookahead == ' ' || lexer->lookahead == '\t') {
        lexer->advance(lexer, true);
    }

    char *keyword_pointer[number_of_words];
    bool continue_check[number_of_words];
    for(int i=0; i<number_of_words; ++i) {
        keyword_pointer[i] = words[i];
        continue_check[i] = true;
    }

    while(true) {
        // At the end of the line
        if(lexer->get_column(lexer) > margin - 1 || lexer->lookahead == '\n' || lexer->lookahead == 0) {
            return false;
        }

        // If all keyword matching fails, move to the end of the line
        bool all_match_failed = true;
        for(int i=0; i<number_of_words; ++i) {
            if(continue_check[i]) {
                all_match_failed = false;
            }
        }

        if(all_match_failed) {
            for(; lexer->get_column(lexer) < margin - 1 && lexer->lookahead != '\n' && lexer->lookahead != 0;
            lexer->advance(lexer, true)) {
            }
            return false;
        }

        // If the head of the line matches any of specified keywords, return true;
        // Graphos: test continue_check first and never move a pointer past the
        // NUL of its keyword (upstream read past the end of the shorter ones).
        int32_t c = lexer->lookahead;
        for(int i=0; i<number_of_words; ++i) {
            if(continue_check[i] && *(keyword_pointer[i]) == 0) {
                return true;
            }
        }

        // matching keywords
        for(int i=0; i<number_of_words; ++i) {
            if(continue_check[i]) {
                char k = *(keyword_pointer[i]);
                continue_check[i] = c == (int32_t)towupper(k) || c == (int32_t)towlower(k);
                (keyword_pointer[i])++;
            }
        }

        // next character
        lexer->advance(lexer, true);
    }

    return false;
}

/* Graphos: `free` selects GnuCOBOL free source format: no sequence area, no
 * indicator column, no right margin, and a line whose first token starts with
 * `>>` (a compiler directive) is skipped as a comment. Fixed format is the
 * upstream behaviour, unchanged. */
static bool scan(void *payload, TSLexer *lexer, const bool *valid_symbols, bool free) {
    const int margin = free ? 0x7fffffff : 72;
    if(lexer->lookahead == 0) {
        return false;
    }

    if(valid_symbols[WHITE_SPACES]) {
        if(is_white_space(lexer->lookahead)) {
            while(is_white_space(lexer->lookahead)) {
                lexer->advance(lexer, true);
            }
            lexer->result_symbol = WHITE_SPACES;
            lexer->mark_end(lexer);
            return true;
        }
    }

    if(!free && valid_symbols[LINE_PREFIX_COMMENT] && lexer->get_column(lexer) <= 5) {
        /* Graphos: the sequence area ends at column 6, at the end of its line
         * or at the end of the file. Upstream advanced until column 6 only,
         * which never comes at the end of the file (advance does not move
         * there, so a short last line hung the parse) and ran a short line
         * into the next one. An empty area is no token. */
        bool consumed = false;
        while(lexer->get_column(lexer) <= 5 && !lexer->eof(lexer) && lexer->lookahead != '\n') {
            lexer->advance(lexer, true);
            consumed = true;
        }
        if(!consumed) {
            return false;
        }
        lexer->result_symbol = LINE_PREFIX_COMMENT;
        lexer->mark_end(lexer);
        return true;
    }

    if(free && valid_symbols[LINE_COMMENT] && lexer->lookahead == '>') {
        lexer->advance(lexer, true);
        if(lexer->lookahead != '>') {
            return false;
        }
        while(lexer->lookahead != '\n' && lexer->lookahead != 0 && !lexer->eof(lexer)) {
            lexer->advance(lexer, true);
        }
        lexer->result_symbol = LINE_COMMENT;
        lexer->mark_end(lexer);
        return true;
    }

    if(!free && valid_symbols[LINE_COMMENT]) {
        if(lexer->get_column(lexer) == 6) {
            if(lexer->lookahead == '*' || lexer->lookahead == '/') {
                while(lexer->lookahead != '\n' && lexer->lookahead != 0 && !lexer->eof(lexer)) {
                    lexer->advance(lexer, true);
                }
                lexer->result_symbol = LINE_COMMENT;
                lexer->mark_end(lexer);
                return true;
            } else {
                lexer->advance(lexer, true);
                lexer->mark_end(lexer);
                return false;
            }
        }
    }

    if(!free && valid_symbols[LINE_SUFFIX_COMMENT]) {
        if(lexer->get_column(lexer) >= 72) {
            while(lexer->lookahead != '\n' && lexer->lookahead != 0 && !lexer->eof(lexer)) {
                lexer->advance(lexer, true);
            }
            lexer->result_symbol = LINE_SUFFIX_COMMENT;
            lexer->mark_end(lexer);
            return true;
        }
    }

    if(valid_symbols[COMMENT_ENTRY]) {
        if(!start_with_word(lexer, any_content_keyword, number_of_comment_entry_keywords, margin)) {
            lexer->mark_end(lexer);
            lexer->result_symbol = COMMENT_ENTRY;
            return true;
        } else {
            return false;
        }
    }

    if(valid_symbols[multiline_string]) {
        while(true) {
            if(lexer->lookahead != '"') {
                return false;
            }
            lexer->advance(lexer, false);
            while(lexer->lookahead != '"' && lexer->lookahead != 0 && lexer->get_column(lexer) < margin) {
                lexer->advance(lexer, false);
            }
            if(lexer->lookahead == '"') {
                lexer->result_symbol = multiline_string;
                lexer->advance(lexer, false);
                lexer->mark_end(lexer);
                return true;
            }
            if(free) {
                return false;
            }
            while(lexer->lookahead != 0 && lexer->lookahead != '\n' && !lexer->eof(lexer)) {
                lexer->advance(lexer, true);
            }
            if(lexer->lookahead == 0) {
                return false;
            }
            lexer->advance(lexer, true);
            int i;
            for(i=0; i<=5; ++i) {
                if(lexer->lookahead == 0 || lexer->lookahead == '\n') {
                    return false;
                }
                lexer->advance(lexer, true);
            }

            if(lexer->lookahead != '-') {
                return false;
            }

            lexer->advance(lexer, true);
            while(lexer->lookahead == ' ' && lexer->get_column(lexer) < margin) {
                lexer->advance(lexer, true);
            }
        }
    }

    return false;
}

bool tree_sitter_COBOL_external_scanner_scan(void *payload, TSLexer *lexer,
                                            const bool *valid_symbols) {
    return scan(payload, lexer, valid_symbols, false);
}

bool tree_sitter_COBOL_free_external_scanner_scan(void *payload, TSLexer *lexer,
                                                 const bool *valid_symbols) {
    return scan(payload, lexer, valid_symbols, true);
}

unsigned tree_sitter_COBOL_external_scanner_serialize(void *payload, char *buffer) {
    return 0;
}

void tree_sitter_COBOL_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
}

void tree_sitter_COBOL_external_scanner_destroy(void *payload) {
}
