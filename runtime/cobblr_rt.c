// The Cobblr runtime, compiled into every program. The declarations must match
// RUNTIME in src/codegen.rs.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

void cobblr_print_text(const char *text, int64_t length) {
    fwrite(text, 1, (size_t)length, stdout);
}

void cobblr_print_int(int64_t value) {
    printf("%lld", (long long)value);
}

void cobblr_print_bool(_Bool value) {
    fputs(value ? "true" : "false", stdout);
}

_Noreturn void cobblr_panic(const char *message, const char *file, int32_t line,
                            int32_t column) {
    // Show what was printed before the panic first.
    fflush(stdout);
    fprintf(stderr, "panic: %s\n --> %s:%d:%d\n", message, file, (int)line,
            (int)column);
    exit(101);
}
