// The Cobblr runtime, compiled into every program. The declarations must match
// RUNTIME in src/codegen.rs.

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void cobblr_print_text(const char *text, int64_t length) {
    fwrite(text, 1, (size_t)length, stdout);
}

void cobblr_print_int(int64_t value) {
    printf("%lld", (long long)value);
}

void cobblr_print_bool(_Bool value) {
    fputs(value ? "true" : "false", stdout);
}

// The fewest digits that read back as the same double, so 0.1 prints as 0.1
// and not 0.1000000000000000055511151231257827.
void cobblr_print_float(double value) {
    if (isnan(value)) {
        fputs("NaN", stdout);
        return;
    }
    if (isinf(value)) {
        fputs(value < 0 ? "-inf" : "inf", stdout);
        return;
    }
    char text[32];
    // 17 significant digits are always enough for a double.
    int digits = 1;
    for (; digits < 17; digits++) {
        snprintf(text, sizeof text, "%.*e", digits - 1, value);
        if (strtod(text, NULL) == value) {
            break;
        }
    }
    // Plain decimals unless that would need many zeros, as in 6.02e+23.
    int exponent = atoi(strchr(text, 'e') + 1);
    if (exponent >= -5 && exponent < 17) {
        int decimals = digits - 1 - exponent;
        printf("%.*f", decimals > 0 ? decimals : 0, value);
    } else {
        fputs(text, stdout);
    }
}

_Noreturn void cobblr_panic(const char *message, const char *file, int32_t line,
                            int32_t column) {
    // Show what was printed before the panic first.
    fflush(stdout);
    fprintf(stderr, "panic: %s\n --> %s:%d:%d\n", message, file, (int)line,
            (int)column);
    exit(101);
}
