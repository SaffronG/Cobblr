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

// Print the fewest digits that read back as the same value, so 0.1 prints as
// 0.1 and not 0.1000000000000000055511151231257827. `is_f32` reads them back
// as an f32, which needs fewer digits.
static void print_shortest(double value, _Bool is_f32) {
    if (isnan(value)) {
        fputs("NaN", stdout);
        return;
    }
    if (isinf(value)) {
        fputs(value < 0 ? "-inf" : "inf", stdout);
        return;
    }
    // 9 significant digits are always enough for an f32, 17 for an f64.
    int max_digits = is_f32 ? 9 : 17;
    char text[32];
    for (int digits = 1; digits <= max_digits; digits++) {
        snprintf(text, sizeof text, "%.*e", digits - 1, value);
        _Bool same = is_f32 ? strtof(text, NULL) == (float)value
                            : strtod(text, NULL) == value;
        if (same) {
            break;
        }
    }

    // `text` is now like -1.2345e+03. Plain decimals unless that would need
    // many zeros, as in 6.02e+23.
    char *e = strchr(text, 'e');
    int exponent = atoi(e + 1);
    if (exponent < -5 || exponent >= 17) {
        fputs(text, stdout);
        return;
    }
    // The significant digits, without the sign and the point.
    char digits[32];
    int count = 0;
    for (char *c = text; c < e; c++) {
        if (*c >= '0' && *c <= '9') {
            digits[count++] = *c;
        }
    }
    if (text[0] == '-') {
        putchar('-');
    }
    if (exponent < 0) {
        fputs("0.", stdout);
        for (int i = -1; i > exponent; i--) {
            putchar('0');
        }
        fwrite(digits, 1, (size_t)count, stdout);
        return;
    }
    // The point goes after exponent + 1 digits, padded with zeros.
    for (int i = 0; i <= exponent || i < count; i++) {
        if (i == exponent + 1) {
            putchar('.');
        }
        putchar(i < count ? digits[i] : '0');
    }
}

void cobblr_print_float(double value) {
    print_shortest(value, 0);
}

void cobblr_print_f32(float value) {
    print_shortest(value, 1);
}

_Noreturn void cobblr_panic(const char *message, const char *file, int32_t line,
                            int32_t column) {
    // Show what was printed before the panic first.
    fflush(stdout);
    fprintf(stderr, "panic: %s\n --> %s:%d:%d\n", message, file, (int)line,
            (int)column);
    exit(101);
}
