// The Cobblr runtime, compiled into every program. The declarations must match
// RUNTIME in src/codegen.rs.
//
// Values cross into C only as pointers and scalars: an LLVM struct passed by
// value does not follow the C calling convention for a struct.

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

_Noreturn void cobblr_panic(const char *message, const char *file, int32_t line,
                            int32_t column) {
    // Show what was printed before the panic first.
    fflush(stdout);
    fprintf(stderr, "panic: %s\n --> %s:%d:%d\n", message, file, (int)line,
            (int)column);
    exit(101);
}

// A bug in the compiler, not in the program: memory freed twice, or freed
// when it was never allocated.
static _Noreturn void heap_bug(const char *what) {
    fflush(stdout);
    fprintf(stderr, "internal error: %s (this is a bug in the Cobblr compiler)\n",
            what);
    exit(102);
}

// ---------- Memory ----------

// Each allocation starts with a header, so that freeing memory twice is
// caught rather than corrupting the heap, and a count of live allocations,
// so that tests can check that every one is freed.
typedef struct {
    uint64_t magic;
    uint64_t size;
} Header;

#define LIVE 0xC0BB1E0A110CA7EDull
#define FREED 0xDEADC0BB1EF4EE00ull

static int64_t live_allocations = 0;

void *cobblr_alloc(int64_t size) {
    Header *header = malloc(sizeof(Header) + (size_t)size);
    if (!header) {
        fflush(stdout);
        fputs("panic: out of memory\n", stderr);
        exit(101);
    }
    header->magic = LIVE;
    header->size = (uint64_t)size;
    live_allocations++;
    return header + 1;
}

// Freeing null does nothing: a moved-out value is all zeros.
void cobblr_free(void *memory) {
    if (!memory) {
        return;
    }
    Header *header = (Header *)memory - 1;
    if (header->magic != LIVE) {
        heap_bug(header->magic == FREED ? "memory freed twice" : "freed memory that was never allocated");
    }
    header->magic = FREED;
    live_allocations--;
    free(header);
}

static void *cobblr_realloc(void *memory, int64_t size) {
    if (!memory) {
        return cobblr_alloc(size);
    }
    Header *header = (Header *)memory - 1;
    if (header->magic != LIVE) {
        heap_bug("resized memory that is not allocated");
    }
    header = realloc(header, sizeof(Header) + (size_t)size);
    if (!header) {
        fflush(stdout);
        fputs("panic: out of memory\n", stderr);
        exit(101);
    }
    header->size = (uint64_t)size;
    return header + 1;
}

// Called when `main` returns. With COBBLR_CHECK_LEAKS set, as the tests do,
// memory never freed is reported as a compiler bug.
void cobblr_exit(void) {
    fflush(stdout);
    if (live_allocations != 0 && getenv("COBBLR_CHECK_LEAKS")) {
        fprintf(stderr,
                "internal error: %lld allocations were never freed (this is a bug in "
                "the Cobblr compiler)\n",
                (long long)live_allocations);
        exit(102);
    }
}

// ---------- Strings ----------

// The layout of Cobblr's `String`, `{ ptr, i64, i64 }` in LLVM.
typedef struct {
    char *ptr;
    int64_t len;
    int64_t cap;
} String;

static void reserve(String *s, int64_t more) {
    int64_t needed = s->len + more;
    if (needed <= s->cap) {
        return;
    }
    int64_t cap = s->cap < 16 ? 16 : s->cap * 2;
    while (cap < needed) {
        cap *= 2;
    }
    s->ptr = cobblr_realloc(s->ptr, cap);
    s->cap = cap;
}

// Free a String's text and leave it empty, so that dropping it again does
// nothing.
void cobblr_string_drop(String *s) {
    cobblr_free(s->ptr);
    s->ptr = NULL;
    s->len = 0;
    s->cap = 0;
}

// A new String with a copy of the text. Empty text allocates nothing.
void cobblr_string_from(String *out, const char *text, int64_t len) {
    out->ptr = NULL;
    out->len = 0;
    out->cap = 0;
    if (len > 0) {
        reserve(out, len);
        memcpy(out->ptr, text, (size_t)len);
        out->len = len;
    }
}

// Compares bytes, then lengths: negative, zero or positive, like memcmp.
int32_t cobblr_text_compare(const char *a, int64_t a_len, const char *b, int64_t b_len) {
    int64_t shorter = a_len < b_len ? a_len : b_len;
    int result = shorter > 0 ? memcmp(a, b, (size_t)shorter) : 0;
    if (result != 0) {
        return result < 0 ? -1 : 1;
    }
    return a_len < b_len ? -1 : a_len > b_len ? 1 : 0;
}

// ---------- Writing ----------
//
// Each function writes to `out`, a String being built, or to stdout when it
// is null: printing and `++` share them.

void cobblr_write_text(String *out, const char *text, int64_t len) {
    if (!out) {
        fwrite(text, 1, (size_t)len, stdout);
        return;
    }
    if (len > 0) {
        reserve(out, len);
        memcpy(out->ptr + out->len, text, (size_t)len);
        out->len += len;
    }
}

static void write_c(String *out, const char *text) {
    cobblr_write_text(out, text, (int64_t)strlen(text));
}

void cobblr_write_int(String *out, int64_t value) {
    char text[32];
    snprintf(text, sizeof text, "%lld", (long long)value);
    write_c(out, text);
}

void cobblr_write_bool(String *out, _Bool value) {
    write_c(out, value ? "true" : "false");
}

// Text in double quotes, with `"`, `\` and control characters escaped as
// they would be written in Cobblr source.
void cobblr_write_quoted(String *out, const char *text, int64_t len) {
    write_c(out, "\"");
    int64_t start = 0;
    for (int64_t i = 0; i < len; i++) {
        unsigned char c = (unsigned char)text[i];
        const char *escape = NULL;
        char hex[8];
        switch (c) {
        case '"': escape = "\\\""; break;
        case '\\': escape = "\\\\"; break;
        case '\n': escape = "\\n"; break;
        case '\t': escape = "\\t"; break;
        case '\r': escape = "\\r"; break;
        case '\0': escape = "\\0"; break;
        default:
            if (c < 0x20 || c == 0x7F) {
                snprintf(hex, sizeof hex, "\\x%02X", c);
                escape = hex;
            }
        }
        if (escape) {
            cobblr_write_text(out, text + start, i - start);
            write_c(out, escape);
            start = i + 1;
        }
    }
    cobblr_write_text(out, text + start, len - start);
    write_c(out, "\"");
}

// Write the fewest digits that read back as the same value, so 0.1 prints as
// 0.1 and not 0.1000000000000000055511151231257827. `is_f32` reads them back
// as an f32, which needs fewer digits.
static void write_shortest(String *out, double value, _Bool is_f32) {
    if (isnan(value)) {
        write_c(out, "NaN");
        return;
    }
    if (isinf(value)) {
        write_c(out, value < 0 ? "-inf" : "inf");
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
        write_c(out, text);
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
    // At most 17 digits, 5 leading zeros, a sign and a point.
    char result[64];
    int n = 0;
    if (text[0] == '-') {
        result[n++] = '-';
    }
    if (exponent < 0) {
        result[n++] = '0';
        result[n++] = '.';
        for (int i = -1; i > exponent; i--) {
            result[n++] = '0';
        }
        memcpy(result + n, digits, (size_t)count);
        n += count;
    } else {
        // The point goes after exponent + 1 digits, padded with zeros.
        for (int i = 0; i <= exponent || i < count; i++) {
            if (i == exponent + 1) {
                result[n++] = '.';
            }
            result[n++] = i < count ? digits[i] : '0';
        }
    }
    cobblr_write_text(out, result, n);
}

void cobblr_write_float(String *out, double value) {
    write_shortest(out, value, 0);
}

void cobblr_write_f32(String *out, float value) {
    write_shortest(out, value, 1);
}
